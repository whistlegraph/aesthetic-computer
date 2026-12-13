import { paintTapeStrings, releasedTimeString } from "../lib/pitch-string.mjs";
// Video, 23.1.26.12.01
// Play back and be able to export / upload a recorded video.

import { generatedTapeAddress, generatedTapeRecipe } from "../lib/bag-address.mjs";
import { synthSpec } from "../lib/synth-tape-format.mjs";
import {
  directionalCruiseTarget,
  easeRateToward,
  crossedBendThreshold,
  scratchProgressDelta,
  scratchRateFromMotion,
  smoothScratchRate,
  tapeTransportRate,
} from "../lib/scratch-physics.mjs";

/* #region ✏️ todo
  + Now
  - [-] Add stamp on export.
  - [] Would I be able hold onto / store the recording similar to a painting
       on the client? So that way refreshing the page can work...
  + Done
  - [x] Add "fuzzy" intro instead of "Get ready..." or a delay or something.
       (Test Pattern)
  - [x] Add "export" or "save" button.
    - [x] Transcode upon tapping export.
      - [x] Reveal download options, based on
           device capability.
  - [x] Factor out / comment or modify th                currentExportType = "";
            } else {
              // Reset flags if no frames availabled video overlay UI code.
  - [x] Fix recording visibility on iOS!
    - [x] Unhandled Promise Rejection
  - [x] Pressing "back" and then going "forward" should restart your recording,
  - [x] Show preview of video immediately when the piece loads if a video
        actually exists.
  - [x] It can be shown in a special DOM layer and this piece can have a clear
        backdrop with a few controls.
  - [x] How to know when we have started printing immediately?
  + Later
  - [] Make multi-scene recordings by not stopping a recording on back / 
       intentionally do multi-scene stuff, perhaps with different configurations
       of images even according to a rhythm, with preloaded piece source code.
  - [] Take advantage of the dead time / transcoding time.
    - [] Show a little game or helpful hint. (💡 @alex)
#endregion */

let postBtn; // POST button for uploading tape
// gif/mp4/zip exports temporarily deprecated in favor of a single Back
// button so cap → back → cap → back is fast. The action handlers below
// stay in place (they no-op because the button refs are undefined) so
// we can re-enable later without diffing this whole file.
let gifBtn;
let mp4Btn;
let zipBtn;
let backBtn; // jumps back to cap so the user can re-shoot quickly

let isPrinting = false;
let isPostingTape = false;
let currentExportType = ""; // Track what's being exported
let currentExportPhase = ""; // Track current phase of export
let exportStatusMessage = ""; // Detailed status message
let printProgress = 0; // Export progress (0-1)
let ellipsisTicker;
let postedTapeCode = null; // Store the tape code after posting for button transformation
let frameCount = 0; // Frame counter for animations like button blinking
let tapeDraft = null; // Private pre-upload descriptor returned by bios.
let tapeDraftState = "idle"; // idle, preparing, uploading, ready, error, finalizing
let finalizeWhenReady = false;

let isExportingGIF = false;
let isExportingFrames = false;
let isExportingWebP = false;
let isExportingAnimWebP = false;
let isExportingAPNG = false;

let isLoadingTape = false; // Loading a tape from !code
let tapeRequest = null; // Owned by the current !code visit until leave().
let tapeLoadPhase = ""; // download, frames, audio
let tapeLoadProgress = 0; // 0-1
let tapeLoadMessage = ""; // Status message

// Video-backed tape (kind:"mp4") playback state. When true the clip plays via
// a DOM <video> in the #underlay (managed by bios) rather than the frame path.
let isMp4Tape = false;

let timelineGrab = null;
let timeline = null;

function scratchDriven() {
  return isScrubbing || inertiaActive || brakeResume || wheelActive || sustained || tapDipTime >= 0;
}

function resetScratch(send) {
  isScrubbing = false;
  inertiaActive = false;
  brakeHolding = false;
  brakeResume = false;
  wheelActive = false;
  sustained = false;
  slowParked = false;
  scrollScrubbing = false;
  tapDipTime = -1;
  chopActive = 0;
  scrubSpeed = 1;
  scratchVelocity = 0;
  driveDirection = 1;
  stickyTargetProgress = null;
  nudgeTapeAudioSpeed(send, 1, {force:true});
}

function paintTimeline(ink, screen, rec, review) {
  const position = timelineGrab?.progress ?? (!deckMode && scratchDriven() ? scrubCurrentProgress : rec.presentProgress);
  const progress = Number.isFinite(position) ? Math.max(0, Math.min(1, position)) : 0;
  const wrist = rec.playbackSource?.controls === "wrist";
  const height = wrist ? 14 : review ? 9 : 16;
  const bottom = screen.height - (review && !wrist ? CONTROL_RAIL_HEIGHT : 0);
  const top = bottom - height;
  const right = Math.max(0, screen.width - 1);
  timeline = { left: 0, right, top, bottom };
  const y = top + Math.floor(height / 2);
  const head = Math.round(right * progress);
  if (deckMode) {
    const semitones = 12 * Math.log2(Math.max(.5, rec.audiblePitch ?? 1));
    const timeActive = timeDrag || stickTime || scrollScrubbing;
    const pitchActive = pitchDrag || stickPitch || wheelPitchUntil > 0;
    const timeWeight = timeActive ? 1 : timeReturn
      ? releasedTimeString(timeReturn, performance.now(), rec.timeSpring) : 0;
    const pitchWeight = pitchActive ? 1 : pitchReturn
      ? Math.max(-.35, Math.min(1, semitones / pitchReturn.semitones)) : 0;
    const held = Math.max(Math.abs(timeWeight), Math.abs(pitchWeight));
    paintTapeStrings(ink, screen.width, top, .5 + (gripX - .5) * held, .5 + (gripY - .5) * held,
      timeActive ? reachX : (timeReturn?.pull || 0) * timeWeight,
      pitchActive ? reachY : (pitchReturn?.pull || 0) * pitchWeight);
    if (!timeActive && timeReturn && timeWeight === 0) timeReturn = undefined;
    if (!pitchActive && pitchReturn && Math.abs(pitchWeight) < .001) pitchReturn = undefined;
  }
  ink(255, 51, 68).box(0, y - 1, screen.width, 3);
  ink(255).box(head, y - 4, 1, 9);
}

// Tape info from bios
let tapeInfo = null; // { frameCount, totalDuration, hasAudio }
let tapeBytes = null; // Encoded tape size in bytes (compact camera clips).
const MAX_TAPE_DURATION = 30; // Must match server limit

// API references needed by receive() function
let apiJump = null; // Stored from boot() for use in receive()
let apiSend = null; // Stored from boot() for sending messages to BIOS

// AudioContext state from BIOS (since sound.bios is false for video piece)
let audioContextState = "suspended"; // suspended, running, closed
let hasAudioContext = false;

// Scrubbing state (STAMPLE-style speed-based scrubbing)
let isScrubbing = false;
let scrubSpeed = 0; // Playback speed: 0=paused, 1=fwd, -1=rev (-4 to +4)
let scrubCurrentProgress = 0; // Position during scrub (0-1)
let inertiaActive = false;
let scrubStripBtn = null; // STAMPLE-like sticky scrub area
let scrubMoved = false; // Prevent tap toggle after a real scrub gesture
let scrubAudioSpeed = 1; // Local estimate of tape audio sampleSpeed

// 🖐️ Touch brake: holding a finger on a playing tape slows it to a stop
// like a record under a hand (pitch bending down with it); letting go spins
// it back up to 1×. A quick tap (released before the brake engages) still
// toggles play/pause.
let brakeHolding = false; // Finger down, speed decaying toward 0
let brakeResume = false; // Finger lifted, speed ramping back to 1
let holdTime = 0; // Seconds the finger has been down without dragging
const BRAKE_ENGAGE_TIME = 0.09; // Hold this long before braking

// The initial touch distinguishes a hold or vertical pitch bend from a
// horizontal drag. Once engaged, each half of the pane controls its signed
// speed. Releasing restores the cruising direction from the live read head.
let elasticAnchorX = null;

// 🖱️ Two-finger scroll drives the scrub too (no tap-drag needed); it eases
// back to 1× when the wheel goes quiet.
let scrollScrubbing = false;
let lastScrollAt = 0;
let wheelTravel = 0;

// 👇 Tap dip: a single tap presses the platter for an instant — the rate
// dips toward 0 and springs back up, one quick audible wow.
let tapDipTime = -1; // ≥0 = seconds elapsed in the dip animation
const TAP_DIP_DURATION = 0.35;
const TAP_DIP_DEPTH = 0.9; // Bottom of the dip reaches 0.1×
let dipBase = 1; // The rate a dip departs from and returns to

// 🅿️ Parked rate: letting go of any gesture keeps the CURRENT rate instead
// of snapping back to 1× — the rate is a setting you performed. Release
// within 0.05 of 1× hands back to normal playback; spacebar always resets.
let sustained = false;
let resumeTarget = 1; // The pre-gesture rate: brake, wheel, and dip return here
const PARK_SNAP = 0.05; // Within this of 1×, a release ends the scrub cleanly

// 🐢 Slow park: letting go below 1× HOLDS that slow rate — it's a setting
// the gesture made, and friction leaves it alone until the next touch.
// Letting go above 1× still glides home to 1× on the wheel's friction.
let slowParked = false;

// 🎰 Wheel: a FLICK release lets the platter run free, then it eases down
// like a prize wheel to the pre-flick rate. A gentle release parks instead.
let wheelActive = false;
let flickVel = 0; // Low-passed platter rate at the end of the gesture
let scratchVelocity = 0;
let lastScratchEventAt = 0;
let driveDirection = 1;
const FLICK_THRESHOLD = 1.2; // Playback-rate magnitude that counts as a throw
const FLICK_KICK = 0.2;

let penX = null;
let deckDirection = 1;
let deckMode = false, pitchDrag = false, timeDrag = false, downY = 0;
let stickPitch = false, stickTime = false;
let gripX = .5, gripY = .5, reachX = 0, reachY = 0;
let timeReturn, pitchReturn;
function releaseTimeString() {
  if (reachX) timeReturn = {at:performance.now(), pull:reachX};
  reachX = 0;
}
let pitchSemitones = 0, downPitch = 0;
let wheelPitchUntil = 0;
function releaseDeckPitch(send) {
  wheelPitchUntil = 0;
  if (reachY && pitchSemitones) pitchReturn = {pull:reachY, semitones:pitchSemitones};
  reachY = 0;
  pitchSemitones = 0;
  send({type:"tape:audio-pitch", content:"release"});
}
function setDeckPitch(semitones, send) {
  pitchSemitones = Math.max(-12, Math.min(12, semitones));
  send({type:"tape:audio-pitch", content:2 ** (pitchSemitones / 12)});
}

// 🎛️ Deck keys (Pioneer-style): ← → beat-jump; holding ↑/↓ chop-repeats a
// beat fraction. chopActive holds the slice length in beats (0 = off).
let chopActive = 0;
let chopStart = 0;
const BEAT_SEC = 0.5; // 120 BPM

// Scrub physics runs on measured wall time, not an assumed tick rate —
// sim ticks at ~120Hz here, and a fixed 1/60 dt made every commanded
// speed land at roughly half its real value.
let scrubLastSimTime = 0;

// 🧪 Synthtape state (`video scrub`): bios fabricates a deterministic test
// tape so scrub feel can be tuned without recording anything. `auto` runs a
// scripted gesture exercise that grades the physics (🧪 SYNTHSCRUB logs).
let isSynthTape = false;
let synthCutAt = null;
function tapeClock(clock) {
  return Number.isFinite(synthCutAt) ? Date.now() - synthCutAt : clock?.time?.()?.getTime?.() ?? Date.now();
}

// 🎚️ Player mixer + multi-window jam coordination (BroadcastChannel).
// Every AC tape window heartbeats on a shared channel; volume auto-scales
// by 1/√N so a band of panes never clips, and freshly-booted panes hold
// silence ("armed") until every sibling is ready — then all drop in on
// the same UTC bar. Timeouts cover a pane that never finishes loading.
let jamChannel = null;
let jamId = null;
let jamPeers = new Map(); // id -> { t, ready }
let jamReady = false; // This window's tape is loaded + presenting
let jamArmed = false; // Holding silence for the coordinated drop
let jamArmedAt = 0; // performance.now() when we became ready
let jamStartAt = 0; // UTC ms of the agreed drop (0 = not yet agreed)
let jamHeartbeat = null;
let lastSentTapeVolume = -1;
let jamScrubbing = false; // This pane is being performed (drives scrub focus)
let stickyGrabProgress = 0; // Where the finger grabbed the tape (sticky drag)
let stickyTargetProgress = null; // Finger-pinned position while dragging
let lastCursorScrub = null; // Tracks cursor mode swaps (precise ↔ active)

const CONTROL_RAIL_HEIGHT = 28;
const JAM_ARM_TIMEOUT = 8000; // A never-loading sibling can't hold us hostage
let synthAuto = false;
let autoScript = null; // Remaining autopilot segments
let autoSeg = null; // Segment currently running
let autoTimer = 0; // Frames elapsed in the current segment
let autoSegStartProgress = 0;
let autoSegStartTime = 0; // Wall clock at segment start, for effective-speed math
let autoDtSum = 0; // Wall time the physics actually integrated this segment
let autoPhysTicks = 0; // Physics executions this segment
let autoSpeedMin = Infinity; // Observed scrubSpeed range this segment
let autoSpeedMax = -Infinity;
let autoPrevPos = null; // Last observed position, for per-tick step anomaly tracing
let autoAnomalies = 0;
let autoMotionSum = 0; // True signed motion integral — wrap-proof, unlike Δposition
let autoChecks = []; // Pass/fail results for the final 🧪 SYNTHSCRUB report

const buttonBottom = 6;
const buttonLeft = 6;
const buttonSpacing = 6;

const debug = false; // Toggle verbose logging for tape export flow

// Handle audio context resume - BIOS will automatically start audio when context becomes available
async function handleAudioContextAndPlay(sound, rec, triggerRender) {
  console.log("🎵 Requesting BIOS to resume audio context - BIOS will auto-start tape audio");
  
  // Send resume request - BIOS will automatically detect tape playing and start audio
  if (apiSend) {
    apiSend({
      type: "audio-context:resume-request",
      content: {
        userGesture: true,
        source: "video-piece-first-tap",
        forceResume: true // Force resume even if state appears to be running
      }
    });
  } else {
    console.warn("🎵 No apiSend available - cannot request audio context resume");
  }
  
  console.log("🎵 Audio context resume requested - BIOS will handle the rest");
  triggerRender();
}

// 🛰️ Join the local jam: open the shared channel, heartbeat readiness,
// prune silent peers. postMessage-family (BroadcastChannel) — works across
// Electron panes and browser tabs on the same origin alike.
function jamJoin(waitForBand = true) {
  if (typeof BroadcastChannel === "undefined" || jamChannel) return;
  jamId = Math.random().toString(36).slice(2, 9);
  jamPeers = new Map();
  jamReady = false;
  jamArmed = waitForBand;
  jamArmedAt = 0;
  jamStartAt = 0;
  jamChannel = new BroadcastChannel("ac-tape-jam" + (new URLSearchParams(location.search).get("splitmix") || ""));
  jamChannel.onmessage = (ev) => {
    const m = ev.data || {};
    if (!m.id || m.id === jamId) return;
    if (m.type === "bye") {
      jamPeers.delete(m.id);
      return;
    }
    jamPeers.set(m.id, {
      t: performance.now(),
      ready: !!m.ready,
      scrub: !!m.scrub,
    });
    // Adopt the earliest announced drop time so the band agrees.
    if (m.startAt && (!jamStartAt || m.startAt < jamStartAt)) {
      jamStartAt = m.startAt;
    }
  };
  jamHeartbeat = setInterval(() => {
    try {
      jamChannel?.postMessage({
        id: jamId,
        type: "hb",
        ready: jamReady,
        startAt: jamStartAt,
        scrub: jamScrubbing, // Focus flag: I'm being performed right now
      });
    } catch {}
    const now = performance.now();
    for (const [id, p] of jamPeers) if (now - p.t > 3000) jamPeers.delete(id);
  }, 250);
}

function jamLeave() {
  try {
    jamChannel?.postMessage({ id: jamId, type: "bye" });
    jamChannel?.close();
  } catch {}
  if (jamHeartbeat) clearInterval(jamHeartbeat);
  jamHeartbeat = null;
  jamChannel = null;
  jamPeers = new Map();
  jamReady = false;
  jamArmed = false;
  jamStartAt = 0;
  lastSentTapeVolume = -1;
}

function ensureScrubStripButton(ui, screen, enabled) {
  if (!enabled) {
    scrubStripBtn = null;
    return;
  }
  const h = Math.max(1, timeline?.top ?? screen.height - CONTROL_RAIL_HEIGHT);
  if (!scrubStripBtn) {
    scrubStripBtn = new ui.Button(0, 0, screen.width, h);
    scrubStripBtn.stickyScrubbing = true;
    scrubStripBtn.noRolloverActivation = true;
  }
  scrubStripBtn.box.x = 0;
  scrubStripBtn.box.y = 0;
  scrubStripBtn.box.w = screen.width;
  scrubStripBtn.box.h = h;
}

function nudgeTapeAudioSpeed(send, targetSpeed, {force=false, spatial=false} = {}) {
  // Absolute rate: the worklet is set to exactly this speed, so repeated
  // gestures can never accumulate drift the way relative shifts did.
  const clampedTarget = Math.max(-24, Math.min(24, targetSpeed));
  if (!force && clampedTarget === scrubAudioSpeed) return;
  if (!force && clampedTarget !== 0 && Math.abs(clampedTarget - scrubAudioSpeed) < 0.0005) return;
  send({ type: "tape:audio-rate", content: spatial ? {spatialRate:clampedTarget} : clampedTarget });
  scrubAudioSpeed = clampedTarget;
}

// Enhanced progress tracking
let exportStartTime = 0; // When export started
let progressHistory = []; // Track progress over time for ETA calculation
let currentStatusAlert = null; // Track current status alert for updates

// Completion message display
let completionMessage = ""; // Message to show when export completes
let completionMessageTimer = 0; // Timer for how long to show completion message

let canvasTransparencyEnsured = false; // Ensure DOM canvas stays transparent
let requestPaint = () => {};

// Progress bar mode configuration
// true = Use native extended progress bar (old mode)
// false = Use baked-in VHS progress bar (new tape-style mode with disk.mjs rendering)
const useExtendedProgressBar = true;



// Request WebP creation from main thread (document not available in worker)
// Note: Optimized to handle large frame counts without memory issues
async function createAnimatedWebP(frames, send) {
  try {
    if (frames.length === 0) return null;
    
    // Calculate frame durations in milliseconds
    const frameData = [];
    for (let i = 0; i < frames.length; i++) {
      const frame = frames[i];
      const timestamp = frame[0]; // timestamp is at index 0
      const imageData = frame[1];  // imageData is at index 1
      
      // Calculate duration until next frame (or default to 16.67ms for 60fps if last frame)
      let duration = 16.67; // Default ~60fps
      if (i < frames.length - 1) {
        duration = frames[i + 1][0] - timestamp;
      }
      
      frameData.push({
        timestamp: timestamp,
        duration: Math.max(10, duration), // Minimum 10ms duration
        width: imageData.width,
        height: imageData.height,
        data: imageData.data // Keep as Uint8ClampedArray for transfer efficiency
      });
    }
    
    // Send message to main thread to create WebP
    return new Promise((resolve) => {
      // Send the create-animated-webp message to main thread
      send({
        type: "create-animated-webp",
        content: {
          frames: frameData
        }
      });
      
      // The main thread will handle the WebP creation and download
      // We resolve immediately since the download happens asynchronously
      resolve(true);
    });
    
  } catch (error) {
    console.error("Error preparing WebP data:", error);
    return null;
  }
}

function meta({ params = [] } = {}) {
  if (/^![a-z0-9]+$/i.test(params[0]) || generatedTapeRecipe(params[0])) {
    return { title: params[0], desc: `Play tape ${params[0]}.` };
  }
}

// 🥾 Boot (Runs once before first paint and sim)

function boot({ wipe, rec, gizmo, jump, notice, store, params, send, hud, system }) {
  tapeRequest?.abort();
  tapeRequest = null;
  isLoadingTape = false;
  // Store API references for use in receive() function
  apiJump = jump;
  apiSend = send;
  
  if (rec.recording) {
    notice("TAPING", ["yellow", "red"]);
    jump("prompt");
    return;
  }
  wipe(0, 0, 0, 0); // Transparent from the start so underlay shows immediately

  // Reset all export states on boot
  isPrinting = false;
  isPostingTape = false;
  currentExportType = "";
  printed = false;
  postedTapeCode = null; // Reset tape code from previous session
  tapeDraft = null;
  tapeDraftState = "idle";
  finalizeWhenReady = false;
  tapeInfo = null; // Reset tape info for new recording
  tapeBytes = null;
  isScrubbing = false;
  inertiaActive = false;
  brakeHolding = false;
  brakeResume = false;
  holdTime = 0;
  elasticAnchorX = null;
  scrollScrubbing = false;
  tapDipTime = -1;
  lastScrollAt = 0;
  wheelActive = false;
  sustained = false;
  slowParked = false;
  chopActive = 0;
  flickVel = 0;
  scratchVelocity = 0;
  lastScratchEventAt = 0;
  driveDirection = 1;
  resumeTarget = 1;
  dipBase = 1;
  scrubSpeed = 0;
  scrubCurrentProgress = 0;
  stickyTargetProgress = null;
  scrubStripBtn = null;
  scrubMoved = false;
  scrubAudioSpeed = 1;
  isMp4Tape = false;
  timelineGrab = null;
  timeline = null;
  lastCursorScrub = null;
  isSynthTape = false; synthCutAt = null;
  deckDirection = 1;
  hud?.qr?.(null);
  const splitDeck = new URLSearchParams(location.search).get("deck") === "1";
  const soloDeck = !splitDeck &&
    (params[0]?.startsWith("!") || params[0] === "scrub" || params[0] === "synth");
  deckMode = splitDeck || soloDeck;
  timeDrag = pitchDrag = stickPitch = stickTime = false;
  pitchSemitones = reachX = reachY = wheelPitchUntil = 0;
  gripX = gripY = .5; timeReturn = pitchReturn = undefined;
  synthAuto = false;
  autoScript = null;
  autoSeg = null;
  autoTimer = 0;
  autoChecks = [];

  // An AC panel can provide its own recorder timeline and media surface.
  // The disk owns the controls and physics for this source as for a posted tape.
  if (rec.playbackSource) {
    tapeInfo = rec.playbackSource;
    scrubLastSimTime = 0;
    return;
  }

  const recipe = generatedTapeRecipe(params[0]);
  if (recipe) params = recipe.split("~").slice(1).concat(params.slice(1));

  // Check if a tape code was passed (e.g., "video !abc")
  if (params[0] && params[0].startsWith("!")) {
    const tapeCode = params[0].substring(1); // Remove the "!" prefix
    console.log("📼 Loading tape by code:", tapeCode);

    // Store the code for HUD display
    postedTapeCode = tapeCode;

    // Real tapes are band members too: join the jam bus so the volume
    // wedge, 1/√N auto-mix, scrub focus, and the coordinated drop all
    // apply — a recorded tape mixes with synthtape stems on the same
    // UTC beat grid.
    jamJoin(!deckMode);
    
    // Set loading state
    isLoadingTape = true;
    tapeLoadPhase = "metadata";
    tapeLoadProgress = 0;
    tapeLoadMessage = "FETCHING TAPE INFO";
    
    hud?.label(`!${tapeCode}`);
    
    // Fetch tape metadata and load
    tapeRequest = new AbortController();
    const { signal } = tapeRequest;
    fetch(`/api/get-tape?code=${encodeURIComponent(tapeCode)}`, { signal })
      .then(res => {
        if (!res.ok) {
          if (res.status === 404) {
            throw new Error(`Tape !${tapeCode} not found`);
          }
          throw new Error(`Failed to load tape: ${res.status}`);
        }
        return res.json();
      })
      .then(metadata => {
        if (signal.aborted) return;
        console.log("📊 Tape metadata:", metadata);
        
        // Check if tape is nuked
        if (metadata.nuked) {
          throw new Error(`Tape !${tapeCode} has been deleted`);
        }

        // Branch on backing store. Video-backed tapes (kind:"mp4", e.g. posted
        // camera-roll clips) play via a DOM <video>; frame-based tapes
        // (kind:"zip", the default) keep the existing frame-extraction path.
        if (metadata.kind === "mp4") {
          isMp4Tape = true;
          tapeLoadPhase = "download";
          tapeLoadProgress = 0;
          tapeLoadMessage = "LOADING VIDEO";

          // /media/tapes/<code>.mp4 redirects to the stored clip (kind-aware
          // route also resolves bare <code>, but the explicit ext is safest).
          const mp4Url = `${location.origin}/media/tapes/${tapeCode}.mp4`;

          console.log("📼 Requesting MP4 tape playback from bios:", mp4Url);
          send({
            type: "tape:play-mp4",
            content: { code: tapeCode, mp4Url, metadata, present: true, soloDeck },
          });

          isLoadingTape = false;
          tapeLoadPhase = "";
          tapeLoadProgress = 0;
          tapeLoadMessage = "";
          requestPaint();
          return;
        }

        tapeLoadPhase = "download";
        tapeLoadProgress = 0;
        tapeLoadMessage = "DOWNLOADING ZIP";

        // Use /media endpoint which handles tape resolution via code
        const zipUrl = `${location.origin}/media/tapes/${tapeCode}`;

        console.log("📦 Requesting tape playback from bios:", zipUrl);

        // Request bios to load and play the tape
        send({
          type: "tape:play",
          content: {
            code: tapeCode,
            zipUrl: zipUrl, soloDeck,
            metadata: metadata
          }
        });
      })
      .catch(err => {
        if (signal.aborted) return;
        console.error("❌ Failed to load tape:", err);
        system?.merry?.tapeReady?.(tapeCode, null, 0);
        notice("TAPE NOT FOUND", ["red"]);
        isLoadingTape = false;
        tapeLoadPhase = "";
        tapeLoadProgress = 0;
        tapeLoadMessage = "";
      });
  } else if (params[0] === "scrub" || params[0] === "synth") {
    // 🧪 Synthtape: `video scrub [duration] [fps]` — bios fabricates a
    // deterministic test tape (scrolling waveform ruler + seamless musical
    // loop). Variants: `break` = one-bar 16th-note breakbeat (2s default),
    // `bar` = a single 2s bar, a bare number = duration in seconds
    // (2s per bar at 120 BPM). Add `auto` for the scripted 🧪 SYNTHSCRUB
    // exercise, reported to the console.
    const tour = system?.merry;
    const touring = tour?.running;
    jamJoin(!touring && !deckMode);
    const play = (rest, replace) => {
      synthAuto = rest.includes("auto");
      const { duration, fps, style } = synthSpec(rest);
      tapeInfo = {totalDuration: duration, hasAudio: true};
      isSynthTape = true;
      isLoadingTape = true;
      tapeLoadPhase = "synth";
      tapeLoadProgress = 0;
      tapeLoadMessage = "SYNTHESIZING TAPE";
      const route = ["video", "scrub", ...rest].join("~");
      hud?.label(generatedTapeAddress(route) || route.replaceAll("~", " "));
      const index = touring ? tour.currentIndex + 1 : 0;
      const next = touring && (tour.pipeline[index] || (tour.loop && (tour.nextOrder || tour.pipeline)[0]));
      const parts = next && next.piece.split("~");
      const warm = parts && parts[0] === "video" && ["scrub","synth"].includes(parts[1]) ? synthSpec(parts.slice(2)) : null;
      synthCutAt = !touring ? null : tour.wallTimeForScore ? tour.wallTimeForScore(tour.currentPieceStart)
        : Date.now() - (tour.getUTCTime() - tour.currentPieceStart) / (tour.timeRate || 1);
      const span = touring ? tour.pipeline[tour.currentIndex].duration / (tour.timeRate || 1) : null;
      send({ type: "tape:play-synth", content: { duration, fps, style, warm, soloDeck, cutAt:synthCutAt, replace, span, tapeRate: tour?.bpm ? tour.bpm / 120 : 1 } });
    };
    play(params.slice(1), false);
    if (touring && !synthAuto) {
      tour.retimeSynth = at => {
        send({type: "tape:tempo", content: {rate: tour.bpm / 120, at}});
      };
      tour.cutSynth = piece => {
        const [disk, mode, ...rest] = piece.split("~");
        if (disk !== "video" || !["scrub", "synth"].includes(mode) || rest.includes("auto") ||
            isPrinting || isPostingTape || synthAuto) return false;
        tapeInfo = null;
        play(rest, true);
        if (!tour.bpm) send({type: "rewrite-url-path", content: {path: "/" + (generatedTapeAddress(piece) || piece)}});
        return true;
      };
    }
  } else {
    // Try to restore cached video from IndexedDB
    store.retrieve("tape", "local:db", (data) => {
      if (data && data.blob) {
        // The video will be automatically presented via rec.present()
      }
    });
    
    rec.present(); // Visually present a recording right away if one exists.
    if (rec.recorded) beginTapeDraft(rec, send);
  }
  
  ellipsisTicker = new gizmo.EllipsisTicker();
}

function beginTapeDraft(rec, send) {
  if (tapeDraftState !== "idle" || !rec?.recorded) return;
  tapeDraftState = "preparing";
  rec.requestFrames((frameData) => {
    if (!frameData?.frames?.length || tapeDraftState === "idle") {
      tapeDraftState = "error";
      if (finalizeWhenReady) {
        finalizeWhenReady = false;
        isPostingTape = false;
        isPrinting = false;
        if (postBtn) postBtn.disabled = false;
      }
      requestPaint();
      return;
    }
    const frames = frameData.frames.map((frame, index) => {
      const [timestamp, imageData] = frame;
      const nextTimestamp = frameData.frames[index + 1]?.[0];
      return {
        timestamp,
        duration: nextTimestamp ? Math.max(10, nextTimestamp - timestamp) : 16.67,
        width: imageData.width,
        height: imageData.height,
        data: imageData.data,
      };
    });
    tapeDraftState = "uploading";
    const chunkSize = 500;
    const totalChunks = Math.ceil(frames.length / chunkSize);
    send({
      type: "create-and-post-tape",
      content: {
        frames: frames.slice(0, chunkSize),
        piece: "video",
        rawAudio: frameData.rawAudio,
        draftOnly: true,
        totalChunks,
      },
    });
    for (let i = 1; i < totalChunks; i++) {
      send({
        type: "create-and-post-tape-chunk",
        content: { frames: frames.slice(i * chunkSize, (i + 1) * chunkSize) },
      });
    }
  });
}

function finalizeTapeDraft(send) {
  if (!tapeDraft || tapeDraftState !== "ready") return false;
  tapeDraftState = "finalizing";
  finalizeWhenReady = false;
  send({
    type: "tape:draft-finalize",
    content: {
      id: tapeDraft.id,
      token: tapeDraft.token,
      metadata: tapeDraft.metadata,
    },
  });
  return true;
}

function cancelTapeDraft(send) {
  send({
    type: "tape:draft-cancel",
    content: tapeDraft ? { id: tapeDraft.id, token: tapeDraft.token } : {},
  });
  tapeDraft = null;
  tapeDraftState = "idle";
  finalizeWhenReady = false;
}

// 🎨 Paint (Executes every display frame)
function paint({
  api,
  system,
  wipe,
  ink,
  ui,
  help,
  hud,
  rec,
  screen,
  paintCount,
  needsPaint,
  sound,
  send,
  num,
  clock,
  cursor,
}) {
  // 🐭 Scrubbing gets the active cursor; at rest, precise.
  if (isScrubbing !== lastCursorScrub) {
    lastCursorScrub = isScrubbing;
    try {
      cursor?.(isScrubbing ? "active" : "precise");
    } catch {}
  }
  if (typeof needsPaint === "function") {
    requestPaint = needsPaint;
  }

  const presenting = rec?.presenting ?? false;
  const playing = rec?.playing ?? false;
  const recPresentProgress = rec?.presentProgress ?? 0;
  const hasRecording = rec?.recorded ?? false;
  const exportAvailable = presenting || hasRecording || recPresentProgress > 0;
  
  // Playback draws its own timeline above the control rail. The system VHS
  // bar remains reserved for recording/export progress.
  if (!isPrinting) {
    rec.tapeProgress = 0;
  }
  
  if (!canvasTransparencyEnsured && api?.canvas) {
    api.canvas.style.backgroundColor = "transparent";
    canvasTransparencyEnsured = true;
  }

  // Keep the merry handoff transparent until playback can draw its timeline.
  wipe(0, 0, 0, 0);
  const touring = system?.merry?.running;
  if (touring && isLoadingTape && !presenting && !isPrinting) {
    paintTimeline(ink, screen, rec, false);
    return true;
  }

  if (presenting && (rec.playbackSource || isSynthTape || tapeRequest) && !isPrinting) {
    if (postedTapeCode && tapeInfo?.totalDuration > 0) {
      system?.merry?.tapeReady?.(postedTapeCode, tapeInfo.totalDuration, rec.presentProgress || 0);
    }
    if (!tapeInfo && !isMp4Tape) send({ type: "tape:get-info" });
    if (!playing && !timelineGrab && !(touring && isLoadingTape) && rec.playbackSource?.controls !== "wrist") ink(255, 200).write("||", { center: "xy" });
    paintTimeline(ink, screen, rec, false);
    return true;
  }

  if (presenting && !playing && !isPrinting) {
    // Paused: subtle overlay without a black background
    ink(255, 200).write("||", { center: "xy" });
    ink(255, 75).box(0, 0, screen.width, screen.height, "inline");
  }

  if (exportAvailable && !isPrinting) {
    ink(0, 0, 0, 105).box(
      0,
      screen.height - CONTROL_RAIL_HEIGHT,
      screen.width,
      CONTROL_RAIL_HEIGHT,
    );
  }

  // Draw export buttons - reposition every frame (simple!)
  if (exportAvailable) {
    const disableExports = isPrinting || isPostingTape;

    // Request tape info if we don't have it yet
    if (tapeInfo === null) {
      send({ type: "tape:get-info" });
    }

    // 📏 Encoded tape size, bottom-center of the control rail — so the cost
    // of an upload is visible before hitting Done.
    if (tapeBytes && !isPrinting) {
      const mb = tapeBytes / 1024 / 1024;
      const sizeLabel = mb >= 10 ? `${mb.toFixed(0)} MB` : `${mb.toFixed(1)} MB`;
      ink(255, 255, 255, 160).write(sizeLabel, {
        x: Math.floor(screen.width / 2),
        y: screen.height - 13,
        center: "x",
      });
    }

    // Only show POST button if tape hasn't been posted yet AND duration is within limit
    const tapeWithinDurationLimit = !tapeInfo || (tapeInfo.totalDuration <= MAX_TAPE_DURATION);
    
    if (!postedTapeCode && tapeWithinDurationLimit && !isSynthTape) {
      if (!postBtn) {
        postBtn = new ui.TextButton("Done", { right: 6, bottom: 6, screen });
      }
      
      if (postBtn.txt !== "Done") {
        postBtn.txt = "Done";
      }
      postBtn.reposition({ right: 6, bottom: 6, screen }, "Done");
      postBtn.disabled = disableExports;
      postBtn.paint(api);
    } else {
      // Hide POST button if already posted or tape too long
      postBtn = undefined;
      
      // Show warning if tape is too long
      if (tapeInfo && tapeInfo.totalDuration > MAX_TAPE_DURATION && !postedTapeCode) {
        ink(255, 200, 100, 200).write(
          `Tape too long: ${tapeInfo.totalDuration.toFixed(1)}s (max ${MAX_TAPE_DURATION}s)`,
          { right: 6, bottom: 6, size: 0.75 }
        );
      }
    }

    // 📥 GIF / MP4 / ZIP export trio, stacked in the bottom-right corner —
    // only for tapes recorded from a KidLisp $code piece (atm); everything
    // else keeps just POST + Back. When the POST button is visible the
    // stack sits just above it; otherwise it starts flush with the bottom.
    const isKidlispTape =
      !isSynthTape &&
      !!(tapeInfo?.cachedCode || tapeInfo?.pieceName?.startsWith?.("$"));

    if (isKidlispTape) {
      const exportRowH = 22;
      let exportBottom = postBtn ? 6 + exportRowH : 6;

      if (!zipBtn) {
        zipBtn = new ui.TextButton("ZIP", { right: 6, bottom: exportBottom, screen });
      }
      zipBtn.reposition({ right: 6, bottom: exportBottom, screen }, "ZIP");
      zipBtn.disabled = disableExports;
      zipBtn.paint(api);
      exportBottom += exportRowH;

      if (!mp4Btn) {
        mp4Btn = new ui.TextButton("MP4", { right: 6, bottom: exportBottom, screen });
      }
      mp4Btn.reposition({ right: 6, bottom: exportBottom, screen }, "MP4");
      mp4Btn.disabled = disableExports;
      mp4Btn.paint(api);
      exportBottom += exportRowH;

      if (!gifBtn) {
        gifBtn = new ui.TextButton("GIF", { right: 6, bottom: exportBottom, screen });
      }
      gifBtn.reposition({ right: 6, bottom: exportBottom, screen }, "GIF");
      gifBtn.disabled = disableExports;
      gifBtn.paint(api);
    } else {
      gifBtn = undefined;
      mp4Btn = undefined;
      zipBtn = undefined;
    }

    // 🔙 Back-to-cap button (bottom-left) for the cap → review → re-cap
    // loop — only when we actually came from recording THIS session.
    // Synthtapes and posted !code tapes have no cap to go back to.
    if (!isSynthTape && !postedTapeCode) {
      if (!backBtn) {
        backBtn = new ui.TextButton("Back", { left: 6, bottom: 6, screen });
      }
      backBtn.reposition({ left: 6, bottom: 6, screen }, "Back");
      backBtn.disabled = disableExports;
      backBtn.paint(api);
    } else {
      backBtn = undefined;
    }
  } else {
    postBtn = undefined;
    gifBtn = undefined;
    mp4Btn = undefined;
    zipBtn = undefined;
    backBtn = undefined;
  }

  ensureScrubStripButton(
    ui,
    screen,
    (rec?.presenting ?? false) && !isPrinting && !isPostingTape,
  );
  
  // Update HUD label to show tape code after posting
  if (postedTapeCode) {
    hud.label(`!${postedTapeCode}`);
  }


  // Export progress display (outside of presenting block so it shows during exports)
  if (isPrinting || (isLoadingTape && !touring)) {
    if (useExtendedProgressBar) {
      ink(0, 0, 0, 180).box(0, 0, screen.width, screen.height);
      
      // Handle tape loading progress
      if (isLoadingTape) {
        const h = 16;
        const barWidth = screen.width - 40;
        const barX = 20;
        const barY = screen.height / 2 - h / 2;
        
        // Draw progress bar background
        ink(0, 50).box(barX, barY, barWidth, h);
        
        // Draw progress bar fill
        const fillWidth = Math.floor(barWidth * tapeLoadProgress);
        if (fillWidth > 0) {
          ink(255, 200, 0).box(barX, barY, fillWidth, h, "fill");
        }
        
        // Draw progress bar outline
        ink(255, 200, 0).box(barX, barY, barWidth, h, "outline");
        
        // Draw loading message
        const progressPercent = Math.floor(tapeLoadProgress * 100);
        const statusText = `${tapeLoadMessage} ${progressPercent}%`;
        ink(255, 200, 0).write(statusText, { 
          x: screen.width / 2, 
          y: barY - 10, 
          center: "x" 
        });
        
        return; // Skip normal export progress display
      }
      
      // Extended progress bar mode (enhanced with detailed phases)
      const h = 16; // Paint a printing / transcoding progress bar.
      
      // Enhanced dynamic text based on export type, phase, and progress
      let text = "";
      let phaseProgress = 0; // Progress within current phase
      
      if (currentExportType === "video") {
        if (printProgress < 0.3) {
          text = "PREPARING FRAMES";
          phaseProgress = printProgress / 0.3;
        } else if (printProgress < 0.7) {
          text = "ENCODING VIDEO";
          phaseProgress = (printProgress - 0.3) / 0.4;
        } else if (printProgress < 0.95) {
          text = "TRANSCODING MP4";
          phaseProgress = (printProgress - 0.7) / 0.25;
        } else {
          text = "FINALIZING VIDEO";
          phaseProgress = (printProgress - 0.95) / 0.05;
        }
      } else if (currentExportType === "gif") {
        // Simplified GIF export status
        if (printProgress < 0.4) {
          text = "PROCESSING FRAMES";
          phaseProgress = printProgress / 0.4;
        } else if (printProgress < 0.9) {
          text = "ENCODING GIF";
          phaseProgress = (printProgress - 0.4) / 0.5;
        } else {
          text = "FINALIZING";
          phaseProgress = (printProgress - 0.9) / 0.1;
        }
      } else if (currentExportType === "post") {
        // Tape posting progress with detailed phases
        if (currentExportPhase === "preparing") {
          text = "PREPARING TAPE";
          phaseProgress = Math.min(printProgress / 0.1, 1);
        } else if (currentExportPhase === "processing" || printProgress < 0.75) {
          text = "PROCESSING FRAMES";
          phaseProgress = (printProgress - 0.1) / 0.65;
        } else if (currentExportPhase === "metadata" || (printProgress >= 0.75 && printProgress < 0.85)) {
          text = "ADDING METADATA";
          phaseProgress = (printProgress - 0.75) / 0.1;
        } else if (currentExportPhase === "zipping" || (printProgress >= 0.85 && printProgress < 0.9)) {
          text = "COMPRESSING ZIP";
          phaseProgress = (printProgress - 0.85) / 0.05;
        } else if (currentExportPhase === "uploading" || printProgress >= 0.9) {
          text = "UPLOADING TO CLOUD";
          phaseProgress = (printProgress - 0.9) / 0.1;
        } else {
          text = "CREATING TAPE";
          phaseProgress = printProgress;
        }
      } else if (currentExportType === "frames") {
        if (printProgress < 0.5) {
          text = "PROCESSING FRAMES";
          phaseProgress = printProgress / 0.5;
        } else if (printProgress < 0.9) {
          text = "CREATING ZIP";
          phaseProgress = (printProgress - 0.5) / 0.4;
        } else {
          text = "FINALIZING ZIP";
          phaseProgress = (printProgress - 0.9) / 0.1;
        }
      // Hidden export types - keeping for future use
      /*
      } else if (currentExportType === "webp") {
        if (printProgress < 0.9) {
          text = "CONVERTING TO WEBP";
        } else {
          text = "CREATING ZIP";
        }
      } else if (currentExportType === "animwebp") {
        text = "CREATING ANIMATED WEBP";
      } else if (currentExportType === "apng") {
        text = "CREATING ANIMATED PNG";
      */
      } else {
        text = "PROCESSING";
        phaseProgress = printProgress;
      }
      
      // Use custom status message if provided
      if (exportStatusMessage && exportStatusMessage.trim().length > 0) {
        text = exportStatusMessage.toUpperCase();
      }
      
      // Add simple animated ellipsis
      const dots = Math.floor(Number(paintCount) / 20) % 4;
      text += ".".repeat(dots);

      const barWidth = Math.max(1, Math.floor(printProgress * screen.width)); // Overall progress
      const phaseBarWidth = Math.max(1, Math.floor(phaseProgress * screen.width)); // Phase progress

      // Calculate ETA if we have progress history
      let etaText = "";
      if (progressHistory.length > 1 && printProgress > 0.05) {
        const now = performance.now();
        const elapsed = (now - exportStartTime) / 1000; // seconds
        const remainingProgress = 1 - printProgress;
        const progressRate = printProgress / elapsed; // progress per second
        
        if (progressRate > 0) {
          const eta = Math.ceil(remainingProgress / progressRate);
          if (eta < 60) {
            etaText = ` • ${eta}s remaining`;
          } else {
            const minutes = Math.floor(eta / 60);
            const seconds = eta % 60;
            etaText = ` • ${minutes}m ${seconds}s remaining`;
          }
        }
      }

      // Draw progress bar background
      ink(0, 0, 80, 180)
        .box(0, screen.height / 2 - h / 2, screen.width, h);
      
      // Draw progress bar fill
      ink(0, 0, 255)
        .box(0, screen.height / 2 - h / 2, barWidth, h);
      
      // Draw percentage text on left
      const percentage = Math.floor(printProgress * 100);
      ink(255, 255, 255)
        .write(`${percentage}%`, { x: 8, y: screen.height / 2 - h / 2 + 4 });
      
      // Draw status text above progress bar
      ink(255, 255, 255)
        .write(text, { center: "x", y: screen.height / 2 - h / 2 - 12 });
    } else {
      // Baked-in VHS progress bar mode (rendered in disk.mjs during recording)
      // Progress bar will be rendered by the VHS tape progress system in disk.mjs
      // We just need to send the progress to the recording system
      // The VHS flickering progress bar overlay is handled automatically by the tapeProgress system
    }
  }

  // Show "NO VIDEO" message only when there is truly no video (not exporting, not loading)
  if (!touring && !presenting && !exportAvailable && !isLoadingTape && paintCount > 16n) {
    ink(40, 0, 0).box(0, 0, screen.width, screen.height);
    ink(180, 0, 0).write("NO VIDEO", { center: "xy" });
  }
  
  if (presenting && !isPrinting && !isLoadingTape) {
    paintTimeline(ink, screen, rec, true);
  }

  // Show completion message if active
  if (completionMessage && completionMessageTimer > 0) {
    // Create a box for the completion message
    const msgWidth = completionMessage.length * 6 + 20; // Approximate text width
    const msgHeight = 24;
    const x = (screen.width - msgWidth) / 2;
    const y = screen.height / 2 - 60; // Above center
    
    // Background box with slight transparency
    ink(0, 200).box(x - 5, y - 5, msgWidth + 10, msgHeight + 10);
    ink(0, 150).box(x, y, msgWidth, msgHeight, "outline");
    
    // Success message text
    ink(0, 255, 0).write(completionMessage, { center: "x", y: y + 8 });
    
    completionMessageTimer--;
    if (completionMessageTimer <= 0) {
      completionMessage = "";
    }
  }

  return false; // Paint on demand — sim decides when (idle ≈ 15Hz).
}

function sim({ needsPaint, rec, send, clock, sound }) {
  ellipsisTicker?.sim();
  frameCount++; // Increment frame counter for animations

  // (The audible metronome click lived here — retired in favor of the
  // silent beat blink top-right; the music itself is the click now.)

  // 🎚️🛰️ Jam mix: readiness → coordinated drop → live volume.
  if (jamChannel && rec?.presenting) {
    if (!jamReady && tapeInfo?.totalDuration) {
      jamReady = true;
      jamArmedAt = performance.now();
    }
    if (jamArmed && jamReady) {
      const peers = [...jamPeers.values()];
      const allReady = peers.length > 0 && peers.every((p) => p.ready);
      const waitedOut = performance.now() - jamArmedAt > JAM_ARM_TIMEOUT;
      const solo = peers.length === 0 && performance.now() - jamArmedAt > 1200;
      if (!jamStartAt && (allReady || waitedOut || solo)) {
        // Everyone applies the same rule against the same UTC clock, so
        // the drop is simultaneous by construction: next bar boundary.
        const nowU = clock?.time?.()?.getTime?.() ?? Date.now();
        const grid = peers.length ? 2000 : 500; // Band: a bar; solo: a beat
        jamStartAt = Math.ceil((nowU + 150) / grid) * grid;
      }
      if (jamStartAt) {
        const nowU = clock?.time?.()?.getTime?.() ?? Date.now();
        if (nowU >= jamStartAt) jamArmed = false; // 🎉 The drop.
      }
    }
    if (tapeInfo?.totalDuration && frameCount % 20 === 0) {
      const pos = scratchDriven() ? scrubCurrentProgress : rec.presentProgress;
      const duration = tapeInfo.totalDuration * 1000;
      const now = tapeClock(clock);
      const beat = BEAT_SEC * 1000;
      const phase = (now - pos * duration) / beat;
      const syncMs = Math.round((phase - Math.round(phase)) * beat);
      const laps = (now % duration) / duration - pos;
      const beats = Math.abs(duration % (beat * 4)) < 25
        ? Math.round((laps - Math.round(laps)) * duration / beat) : 0;
      send({ type: "tape:telemetry", content: { pos, rate: scratchDriven() ? scrubSpeed : rec.playing ? 1 : 0,
        syncMs, beats, locked: Math.abs(syncMs) < 60, scrubbing: isScrubbing, style: postedTapeCode || "synth" } });
    }
    // Keep the performed part just above the ensemble.
    jamScrubbing =
      isScrubbing ||
      wheelActive ||
      brakeResume ||
      chopActive > 0 ||
      (sustained && Math.abs(scrubSpeed - 1) > 0.06);
    const peerScrubbing = [...jamPeers.values()].some((p) => p.scrub);

    // Auto-mix: fader × 1/√(windows) — more panes, softer each, no clipping.
    const autoGain = 1 / Math.sqrt(1 + jamPeers.size);
    let focus = 1;
    if (jamScrubbing) focus = 1.12;
    else if (peerScrubbing) focus = 0.91;
    const target = jamArmed ? 0 : Math.min(1, autoGain * focus);
    if (Math.abs(target - lastSentTapeVolume) > 0.004) {
      lastSentTapeVolume = target;
      send({ type: "tape:volume", content: target });
    }
  }

  // Measured wall-time per sim tick — the scrub physics scales by this so
  // commanded speed means tape-seconds per wall-second at any tick rate.
  // Sim calls arrive in bursts, so the clamp must stay generous: it only
  // guards against a suspended tab, not ordinary burst gaps.
  const simNow = performance.now();
  const simDt = scrubLastSimTime
    ? Math.min(0.25, (simNow - scrubLastSimTime) / 1000)
    : 1 / 60;
  scrubLastSimTime = simNow;
  if (wheelPitchUntil && simNow >= wheelPitchUntil) releaseDeckPitch(send);

  // 🧪 Synthtape autopilot: drive the same scrub state the finger would,
  // segment by segment, and grade the resulting motion.
  if (synthAuto && rec?.presenting && !isLoadingTape) {
    autopilot(rec, send, simDt);
  }

  if (typeof needsPaint === "function") {
    requestPaint = needsPaint;
    if (
      isPrinting ||
      isLoadingTape ||
      completionMessageTimer > 0 ||
      isScrubbing || // Keep painting during scrubbing
      inertiaActive || // Keep painting during inertia
      brakeHolding || // Keep painting while the touch brake slows the tape
      brakeResume || // Keep painting while it spins back up
      wheelActive || // Keep painting while the wheel spins down
      (sustained && Math.abs(scrubSpeed - 1) > 0.004) || // Actively leaning
      tapDipTime >= 0 ||
      (deckMode && (Math.abs((rec?.audibleRate ?? deckDirection) - deckDirection) > .001 ||
                    Math.abs((rec?.audiblePitch ?? 1) - 1) > .001))
    ) {
      needsPaint();
    } else if (
      (rec?.presenting ?? false) ||
      (rec?.playing ?? false) ||
      (rec?.recording ?? false) ||
      ((rec?.tapeProgress ?? 0) > 0 && (rec?.tapeProgress ?? 0) < 1) ||
      (postedTapeCode && !isMp4Tape)
    ) {
      // The underlay plays independently. The timeline redraws on progress events.
      if (frameCount % 4 === 0) needsPaint();
    }
  }
  
  // 🖐️ Touch brake engage: a held (non-dragging) finger on a playing tape
  // starts slowing it to a stop after a short threshold, so a quick tap
  // still toggles play/pause.
  if (
    scrubStripBtn?.down &&
    !isScrubbing &&
    !inertiaActive &&
    !brakeResume &&
    !scrubMoved &&
    !pitchDrag &&
    rec?.presenting &&
    rec?.playing
  ) {
    holdTime += simDt;
    if (holdTime >= BRAKE_ENGAGE_TIME) {
      brakeHolding = true;
      isScrubbing = true;
      scrubMoved = true; // A brake is a gesture, not a tap — no toggle on lift
      // Brake from the current rate — the parked rate if one is set — and
      // remember it so the release spins back up to it.
      resumeTarget = sustained ? scrubSpeed : deckDirection;
      if (!sustained) scrubCurrentProgress = rec.presentProgress || 0;
      scrubSpeed = resumeTarget;
      sustained = false;
      send({
        type: "recorder:present:seek",
        content: { progress: scrubCurrentProgress, speedScrub: true, scrubbing: true, recordBrake:deckMode },
      });
    }
  } else if (!scrubStripBtn?.down) {
    holdTime = 0;
  }

  // 👇 Tap dip animation: rate sags along a half-sine and springs back to
  // the rate it departed from, then lands (normal play or parked).
  if (tapDipTime >= 0 && rec?.presenting) {
    tapDipTime += simDt;
    const phase = Math.min(1, tapDipTime / TAP_DIP_DURATION);
    scrubSpeed = dipBase * (1 - TAP_DIP_DEPTH * Math.sin(Math.PI * phase));
    if (phase >= 1) {
      // Lands as a seamless park at the departed rate — no handoff jump.
      tapDipTime = -1;
      scrubSpeed = dipBase;
      sustained = true;
      slowParked = Math.abs(dipBase) < 1;
    }
  }

  // Speed-based scrubbing physics (STAMPLE-style: drag velocity = playback speed)
  if (
    scratchDriven() && !(deckMode && brakeHolding) &&
    rec?.presenting
  ) {
    const totalDuration = tapeInfo?.totalDuration || 10; // seconds
    // Decay/ramp factors below were tuned at 60fps; raise them to the
    // measured tick so the feel is identical at any sim rate.
    const rate = simDt * 60;

    // ✊📌 The hand owns position, while a damped velocity drives sound.
    // Holding still settles to silence instead of alternating between a
    // one-tick speed spike and a stop as touch events arrive.
    const fingerPinned = isScrubbing && stickyTargetProgress !== null;
    if (fingerPinned) {
      const idleSeconds = Math.max(0, (performance.now() - lastScratchEventAt) / 1000);
      const targetVelocity =
        scratchVelocity * Math.exp(-Math.max(0, idleSeconds - 0.04) * 22);
      const velocityBlend = 1 - Math.exp(-28 * simDt);
      scrubSpeed += (targetVelocity - scrubSpeed) * velocityBlend;
      scrubSpeed = Math.max(-24, Math.min(24, scrubSpeed));
      scrubCurrentProgress = stickyTargetProgress;
    } else {
      // Free platter: integrate rate into position after the hand lets go.
      scrubCurrentProgress += scrubSpeed * simDt / totalDuration;
    }
    autoDtSum += simDt; // 🧪 Physics wall-time integration, for autopilot grading
    autoPhysTicks += 1;
    autoSpeedMin = Math.min(autoSpeedMin, scrubSpeed);
    autoSpeedMax = Math.max(autoSpeedMax, scrubSpeed);
    autoMotionSum += (scrubSpeed * simDt) / totalDuration;

    // The tape is a loop — wrap at the seam, so holding or scrubbing
    // through the ends keeps going instead of cutting.
    scrubCurrentProgress = ((scrubCurrentProgress % 1) + 1) % 1;

    // Held frame decks run their signed rate on the worklet. MP4 still
    // receives explicit positions while the native decoder is paused.
    if (!(deckMode && (timeDrag || stickTime) && isScrubbing && !isMp4Tape)) {
      send({type:"recorder:present:seek", content:{progress:scrubCurrentProgress, speedScrub:true}});
      if (!(deckMode && sustained && !isScrubbing)) nudgeTapeAudioSpeed(send, scrubSpeed);
    }

    // 🖐️ Brake hold: speed sags toward 0 under the finger — deeeessshshvuueee.
    if (brakeHolding && isScrubbing) {
      scrubSpeed *= Math.pow(0.85, rate);
      if (Math.abs(scrubSpeed) < 0.02) scrubSpeed = 0;
    }

    // 🖱️ Scroll release: the wheel went quiet — a seamless park at the
    // landed rate (pinned to exactly 1 when close).
    if (scrollScrubbing && isScrubbing && performance.now() - lastScrollAt > 150) {
      scrollScrubbing = false;
      if (deckMode) releaseTimeString();
      tapDipTime = -1;
      isScrubbing = false;
      if (Math.abs(scrubSpeed - 1) < PARK_SNAP) scrubSpeed = 1;
      slowParked = Math.abs(scrubSpeed) < 1; // 🐢 Sub-1× release stays slow
      driveDirection = directionalCruiseTarget(scrubSpeed);
      sustained = true;
    }

    // 🎰 Wheel spin-down: after a flick the platter runs free, then eases
    // down like a prize wheel to the pre-flick rate.
    if (wheelActive && !isScrubbing) {
      scrubSpeed = easeRateToward(
        scrubSpeed,
        resumeTarget,
        Math.pow(0.94, rate),
      );
      if (Math.abs(scrubSpeed - resumeTarget) < 0.04) {
        // Lands as a seamless park — the drive keeps running, no handoff.
        wheelActive = false;
        scrubSpeed = resumeTarget;
        sustained = true;
        slowParked = false; // A flick always lands at cruise (±1×)
      }
    }

    // 🌀🕰️ Bearing + net-time PLL: a released/parked rate glides home, and
    // "home" is the AC network-clock phase grid — not just 1×. The target
    // rate is 1× plus a phase-correcting lean (up to ±35%, decaying to 0 as
    // the loop comes into phase), and the rate eases toward it smoothly, so
    // it's always the same gesture: let go, the wheel finds the groove and
    // locks. Never a jump. (A held chop owns position — it opts out.)
    if (sustained && !isScrubbing && !chopActive) {
      if (deckMode) {
        // Give control back to the sample clock after touch, wheel or deck keys.
        sustained = false;
        slowParked = false;
        scrubAudioSpeed = null;
        send({type:"recorder:present:seek", content:{releaseDrive:true, direction:deckDirection, elastic:true}});
      } else if (slowParked) {
        // 🐢 A sub-1× park holds its rate — no bearing glide, no PLL.
      } else if (driveDirection < 0) {
        // A reverse throw settles at reverse 1× and never crosses zero.
        scrubSpeed += (-1 - scrubSpeed) * (1 - Math.pow(0.94, rate));
        if (Math.abs(scrubSpeed + 1) < 0.004) scrubSpeed = -1;
      } else {
        const durMs = totalDuration * 1000;
        const nowMs = tapeClock(clock);
        const beatMs = BEAT_SEC * 1000;
        let beatResid = (nowMs - scrubCurrentProgress * durMs) % beatMs;
        if (beatResid < 0) beatResid += beatMs;
        if (beatResid > beatMs / 2) beatResid -= beatMs;
        const phaseErr = beatResid / durMs;
        const lean = Math.max(-0.08, Math.min(0.08, phaseErr * 1.4));
        const targetRate = 1 + lean;
        scrubSpeed += (targetRate - scrubSpeed) * (1 - Math.pow(0.94, rate));
        if (Math.abs(scrubSpeed - 1) < 0.004 && Math.abs(phaseErr) < 0.0015) {
          scrubSpeed = 1;
          sustained = false;
          nudgeTapeAudioSpeed(send, 1);
          send({
            type: "recorder:present:seek",
            content: { progress: scrubCurrentProgress, scrubEnd: true },
          });
        }
      }
    }

    // 🌀 Chop repeat: while ↑/↓ is held, loop a beat-fraction slice —
    // glitch stutter, Pioneer-style.
    if (chopActive && rec?.presenting) {
      const chopLen = (chopActive * BEAT_SEC) / totalDuration;
      let rel = scrubCurrentProgress - chopStart;
      if (rel < -0.5) rel += 1;
      else if (rel > 0.5) rel -= 1;
      if (rel >= chopLen || rel < 0) {
        scrubCurrentProgress = chopStart;
        send({
          type: "recorder:present:seek",
          content: { progress: chopStart, speedScrub: true },
        });
        send({ type: "tape:audio-pos", content: chopStart });
      }
    }

    // 🖐️ Brake release: spin back up to the pre-gesture rate.
    if (brakeResume && !isScrubbing) {
      scrubSpeed += (resumeTarget - scrubSpeed) * (1 - Math.pow(0.88, rate));
      if (Math.abs(scrubSpeed - resumeTarget) < 0.05) {
        // Lands as a seamless park — the drive keeps running, no handoff.
        brakeResume = false;
        scrubSpeed = resumeTarget;
        driveDirection = directionalCruiseTarget(resumeTarget);
        sustained = true;
        slowParked = Math.abs(resumeTarget) < 1; // Braking from a slow park returns to it
      }
    }

    // Inertia: speed decays toward 0, then resume normal play
    if (inertiaActive && !isScrubbing) {
      scrubSpeed *= Math.pow(0.88, rate);
      if (Math.abs(scrubSpeed) < 0.04) {
        inertiaActive = false;
        scrubSpeed = 0;
        nudgeTapeAudioSpeed(send, 1);
        send({
          type: "recorder:present:seek",
          content: { progress: scrubCurrentProgress, scrubEnd: true },
        });
        // Pause disabled — the tape always rolls.
      }
    }

    requestPaint();
  }
}

let printed = false;

// ✒ Act (Runs once per user interaction)
function act({
  event: e,
  rec,
  ui,
  download,
  num,
  jump,
  sound,
  zip,
  send,
  store,
  needsPaint,
  screen,
  geo,
  system,
  pen,
}) {
  // Extract synth from sound object for backward compatibility
  const { synth } = sound;
  if (typeof needsPaint === "function") {
    requestPaint = needsPaint;
  }

  const triggerRender = () => requestPaint();
  const exportAvailable =
    (rec?.presenting ?? false) ||
    (rec?.recorded ?? false) ||
    ((rec?.presentProgress ?? 0) > 0);


  // A resting stick emits no new event when the tape finishes loading.
  if (deckMode && e.is("recorder:presented")) {
    // A merry cut starts the new voice at its downbeat. Reapply the controls
    // still held on the new section, including a stationary finger or stick.
    if (timeDrag || stickTime || scrollScrubbing || brakeHolding) {
      send({type:"recorder:present:seek", content:{speedScrub:true, recordBrake:brakeHolding}});
      if (!brakeHolding) nudgeTapeAudioSpeed(send, scrubSpeed, {force:true, spatial:true});
    }
    if (pitchDrag || stickPitch || wheelPitchUntil) setDeckPitch(pitchSemitones,send);
    send({type:"tape:stick-ready"});
  }
  // Handle system messages first
  if (handleSystemMessage({ event: e, rec, needsPaint, jump })) {
    return; // Exit early if a system message was handled
  }

  if (e.is("split:stick")) {
    if (!deckMode || !rec.presenting) return;
    const x = Math.max(-1, Math.min(1, Number(e.content?.x) || 0));
    const y = Math.max(-1, Math.min(1, Number(e.content?.y) || 0));
    if (y) {
      gripX = gripY = .5;
      pitchReturn = undefined; reachY = y / 2;
      setDeckPitch(-12 * y, send);
    } else if (stickPitch) releaseDeckPitch(send);
    stickPitch = y !== 0;
    if (x) {
      if (!stickTime) {
        if (!rec.playing) rec.play();
        scrubCurrentProgress = rec.presentProgress || 0;
        scrubAudioSpeed = null;
        isScrubbing = true;
        send({type:"recorder:present:seek", content:{progress:scrubCurrentProgress, speedScrub:true}});
      }
      gripX = gripY = .5;
      timeReturn = undefined; reachX = x / 2;
      scrubSpeed = tapeTransportRate(x);
      nudgeTapeAudioSpeed(send, scrubSpeed, {spatial:true});
    } else if (stickTime) {
      releaseTimeString();
      isScrubbing = false;
      scrubAudioSpeed = null;
      send({type:"recorder:present:seek", content:{releaseDrive:true, direction:deckDirection, elastic:true}});
    }
    stickTime = x !== 0;
    triggerRender();
    return;
  }

  if (postedTapeCode && e.is("tape:error")) system?.merry?.tapeReady?.(postedTapeCode, null, 0);
  if (e.is("tape:info-reply") || e.is("tape:audio-context-state")) {
    receive(e);
    return;
  }
  if (timelineGrab || (rec.presenting && !isPrinting && e.is("touch") && timeline &&
    e.y >= timeline.top && e.y <= timeline.bottom && e.x >= timeline.left - 3 && e.x <= timeline.right + 3)) {
    if (!timelineGrab) {
      timelineGrab = {
        pointer:e.pointer, track:timeline, resume:rec.playing, progress:rec.presentProgress,
        live:rec.playing && (deckMode || isSynthTape || !!postedTapeCode),
      };
      resetScratch(send);
      if (!timelineGrab.live) rec.pause();
    }
    const cancelled = e.is("ui:cancel-interactions");
    if (!cancelled && e.pointer !== timelineGrab.pointer) return;
    const end = cancelled || e.is("lift");
    if (e.is("touch") || e.is("draw") || end) {
      const { left, right } = timelineGrab.track;
      if (!cancelled && Number.isFinite(e.x)) timelineGrab.progress = Math.max(0, Math.min(1, (e.x - left) / Math.max(1, right - left)));
      const progress = timelineGrab.progress;
      if (timelineGrab.live) {
        send({type:"recorder:present:seek", content:end ? {releaseDrive:true, direction:deckDirection, progress}
          : {progress, speedScrub:true, pin:true, place:e.is("touch")}});
      } else send({ type: "recorder:present:seek", content: { progress, scrubbing: !end, scrubEnd: end } });
      if (end) {
        if (!timelineGrab.live && timelineGrab.resume) rec.play();
        timelineGrab = null;
      }
      triggerRender();
    }
    return;
  }

  if (
    !rec.presenting &&
    (isScrubbing || inertiaActive || brakeHolding || brakeResume || wheelActive || sustained)
  ) {
    isScrubbing = false;
    inertiaActive = false;
    brakeHolding = false;
    brakeResume = false;
    wheelActive = false;
    sustained = false;
    slowParked = false;
    holdTime = 0;
    flickVel = 0;
    scratchVelocity = 0;
    lastScratchEventAt = 0;
    driveDirection = 1;
    scrubSpeed = 0;
    scrubMoved = false;
    nudgeTapeAudioSpeed(send, 1);
  }

  if (!rec.printing && !isPrinting && !rec.playbackSource && !tapeRequest && !isSynthTape) {
    const allowExport = exportAvailable && !isPostingTape;

    // 🔙 Back to cap so the user can immediately re-shoot.
    backBtn?.act(e, {
      push: () => {
        cancelTapeDraft(send);
        // Drop the current tape and any cached export / playback state
        // so cap.mjs starts clean and stale UI (progress bar, scrub
        // strip, post button) doesn't bleed through to the next visit.
        try {
          rec?.slate?.();
          if (rec) {
            rec.tapeProgress = 0;
            rec.printing = false;
            rec.presenting = false;
            rec.recorded = false;
            rec.presentProgress = 0;
          }
        } catch {}
        isPrinting = false;
        isPostingTape = false;
        isExportingGIF = false;
        isExportingFrames = false;
        isExportingWebP = false;
        isExportingAnimWebP = false;
        isExportingAPNG = false;
        currentExportType = "";
        currentExportPhase = "";
        exportStatusMessage = "";
        printProgress = 0;
        progressHistory = [];
        exportStartTime = 0;
        completionMessage = "";
        completionMessageTimer = 0;
        postedTapeCode = null;
        tapeInfo = null;
        isScrubbing = false;
        inertiaActive = false;
        brakeHolding = false;
        brakeResume = false;
        holdTime = 0;
        scrubSpeed = 0;
        scrubMoved = false;
        scrubCurrentProgress = 0;
        scrubAudioSpeed = 1;
        scrubStripBtn = null;
        backBtn = undefined;
        postBtn = undefined;
        gifBtn = undefined;
        mp4Btn = undefined;
        zipBtn = undefined;
        jump("cap");
      },
    });

    gifBtn?.act(e, {
      down: () => {
        synth({
          type: "sine",
          tone: 500,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.001,
        });
      },
      push: async () => {
        if (!allowExport || isExportingGIF) return;

        isExportingGIF = true;
        isPrinting = true;
        currentExportType = "gif";
        currentExportPhase = "analyzing";
        exportStatusMessage = "STARTING GIF EXPORT";
        printProgress = 0.01;
        exportStartTime = performance.now();
        progressHistory = [];
        gifBtn.disabled = true;

        if (!useExtendedProgressBar && rec) {
          rec.tapeProgress = 0.01;
        }

        triggerRender();

        try {
          rec.requestFrames(async (frameData) => {
            if (frameData.frames && frameData.frames.length > 0) {
              const processedFrames = frameData.frames.map((frame, index) => {
                const [timestamp, imageData, penData] = frame;
                let duration = 16.67;
                if (index < frameData.frames.length - 1) {
                  const nextTimestamp = frameData.frames[index + 1][0];
                  duration = Math.max(10, nextTimestamp - timestamp);
                }
                return {
                  timestamp,
                  originalTimestamp: timestamp,
                  duration,
                  width: imageData.width,
                  height: imageData.height,
                  data: imageData.data,
                  penData,
                };
              });

              // Send frames in chunks to avoid memory issues
              const CHUNK_SIZE = 500; // Smaller chunks for processed frames (they're larger)
              const totalFrames = processedFrames.length;
              const totalChunks = Math.ceil(totalFrames / CHUNK_SIZE);
              
              if (totalChunks > 1) {
                console.log(`📦 GIF: Sending ${totalFrames} processed frames in ${totalChunks} chunks`);
                
                // Send first chunk with metadata
                send({
                  type: "create-animated-gif",
                  content: { 
                    frames: processedFrames.slice(0, CHUNK_SIZE),
                    chunkIndex: 0,
                    totalChunks: totalChunks,
                    totalFrames: totalFrames
                  },
                });
                
                // Send remaining chunks
                for (let i = 1; i < totalChunks; i++) {
                  const start = i * CHUNK_SIZE;
                  const end = Math.min(start + CHUNK_SIZE, totalFrames);
                  
                  await new Promise(resolve => setTimeout(resolve, 10));
                  
                  send({
                    type: "create-animated-gif-chunk",
                    content: { 
                      frames: processedFrames.slice(start, end),
                      chunkIndex: i,
                      totalChunks: totalChunks
                    },
                  });
                }
              } else {
                // Single chunk, send normally
                send({
                  type: "create-animated-gif",
                  content: { frames: processedFrames },
                });
              }
            } else {
              console.warn("No frames available for GIF export");
              isPrinting = false;
              isExportingGIF = false;
              currentExportType = "";
              currentExportPhase = "";
              exportStatusMessage = "";
              exportStartTime = 0;
              progressHistory = [];
              gifBtn.disabled = false;
              triggerRender();
            }
          });
        } catch (error) {
          console.error("Error exporting GIF:", error);
          isPrinting = false;
          isExportingGIF = false;
          currentExportType = "";
          currentExportPhase = "";
          exportStatusMessage = "";
          exportStartTime = 0;
          progressHistory = [];
          gifBtn.disabled = false;
          triggerRender();
        }

        synth({
          type: "sine",
          tone: 750,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.005,
        });
      },
    });

    mp4Btn?.act(e, {
      down: () => {
        synth({
          type: "sine",
          tone: 600,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.001,
        });
      },
      push: async () => {
        if (!allowExport) return;

        isPrinting = true;
        currentExportType = "video";
        currentExportPhase = "preparing";
        exportStatusMessage = "STARTING MP4 EXPORT";
        printProgress = 0.01;
        exportStartTime = performance.now();
        progressHistory = [];
        mp4Btn.disabled = true;

        if (!useExtendedProgressBar && rec) {
          rec.tapeProgress = 0.01;
        }

        triggerRender();

        try {
          rec.requestFrames(async (frameData) => {
            if (frameData.frames && frameData.frames.length > 0) {
              const processedFrames = frameData.frames.map((frame, index) => {
                const [timestamp, imageData] = frame;
                let duration = 16.67;
                if (index < frameData.frames.length - 1) {
                  const nextTimestamp = frameData.frames[index + 1][0];
                  duration = Math.max(8.33, Math.min(50, nextTimestamp - timestamp));
                }
                return {
                  timestamp,
                  originalTimestamp: timestamp,
                  duration,
                  width: imageData.width,
                  height: imageData.height,
                  data: imageData.data,
                };
              });

              // Send frames in chunks to avoid memory issues
              const CHUNK_SIZE = 500;
              const totalFrames = processedFrames.length;
              const totalChunks = Math.ceil(totalFrames / CHUNK_SIZE);
              
              if (totalChunks > 1) {
                console.log(`📦 MP4: Sending ${totalFrames} processed frames in ${totalChunks} chunks`);
                
                send({
                  type: "create-animated-mp4",
                  content: { 
                    frames: processedFrames.slice(0, CHUNK_SIZE),
                    chunkIndex: 0,
                    totalChunks: totalChunks,
                    totalFrames: totalFrames
                  },
                });
                
                for (let i = 1; i < totalChunks; i++) {
                  const start = i * CHUNK_SIZE;
                  const end = Math.min(start + CHUNK_SIZE, totalFrames);
                  const chunk = processedFrames.slice(start, end);
                  
                  await new Promise(resolve => setTimeout(resolve, 10));
                  
                  send({
                    type: "create-animated-mp4-chunk",
                    content: { 
                      frames: chunk,
                      chunkIndex: i,
                      totalChunks: totalChunks
                    },
                  });
                }
                
                console.log(`✅ MP4: Finished sending all ${totalChunks} chunks`);
              } else {
                send({
                  type: "create-animated-mp4",
                  content: { frames: processedFrames },
                });
              }
            } else {
              console.warn("No frames available for MP4 export");
              isPrinting = false;
              currentExportType = "";
              currentExportPhase = "";
              exportStatusMessage = "";
              exportStartTime = 0;
              progressHistory = [];
              mp4Btn.disabled = false;
              triggerRender();
            }
          });
        } catch (error) {
          console.error("Error exporting MP4:", error);
          isPrinting = false;
          currentExportType = "";
          currentExportPhase = "";
          exportStatusMessage = "";
          exportStartTime = 0;
          progressHistory = [];
          mp4Btn.disabled = false;
          triggerRender();
        }

        synth({
          type: "sine",
          tone: 800,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.005,
        });
      },
    });

    zipBtn?.act(e, {
      down: () => {
        synth({
          type: "sine",
          tone: 650,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.001,
        });
      },
      push: async () => {
        if (!allowExport || isExportingFrames) return;

        isExportingFrames = true;
        isPrinting = true;
        currentExportType = "frames";
        currentExportPhase = "preparing";
        exportStatusMessage = "STARTING ZIP EXPORT";
        printProgress = 0.01;
        exportStartTime = performance.now();
        progressHistory = [];
        zipBtn.disabled = true;

        if (!useExtendedProgressBar && rec) {
          rec.tapeProgress = 0.01;
        }

        triggerRender();

        try {
          rec.requestFrames(async (frameData) => {
            if (frameData.frames && frameData.frames.length > 0) {
              const framesToProcess = frameData.frames.map((frame, index) => {
                const [timestamp, imageData] = frame;
                let duration = 16.67;
                if (index < frameData.frames.length - 1) {
                  const nextTimestamp = frameData.frames[index + 1][0];
                  duration = Math.max(10, nextTimestamp - timestamp);
                }
                return {
                  timestamp,
                  duration,
                  width: imageData.width,
                  height: imageData.height,
                  data: imageData.data,
                };
              });

              // Send frames in chunks to avoid memory issues
              const CHUNK_SIZE = 500; // Smaller chunks for processed frames
              const totalFrames = framesToProcess.length;
              const totalChunks = Math.ceil(totalFrames / CHUNK_SIZE);
              
              if (totalChunks > 1) {
                console.log(`📦 ZIP: Sending ${totalFrames} processed frames in ${totalChunks} chunks`);
                
                // Send first chunk with metadata
                send({
                  type: "create-animated-frames-zip",
                  content: { 
                    frames: framesToProcess.slice(0, CHUNK_SIZE),
                    chunkIndex: 0,
                    totalChunks: totalChunks,
                    totalFrames: totalFrames
                  },
                });
                
                // Send remaining chunks
                for (let i = 1; i < totalChunks; i++) {
                  const start = i * CHUNK_SIZE;
                  const end = Math.min(start + CHUNK_SIZE, totalFrames);
                  const chunk = framesToProcess.slice(start, end);
                  
                  // Small delay to prevent overwhelming
                  await new Promise(resolve => setTimeout(resolve, 10));
                  
                  send({
                    type: "create-animated-frames-zip-chunk",
                    content: { 
                      frames: chunk,
                      chunkIndex: i,
                      totalChunks: totalChunks
                    },
                  });
                }
                
                console.log(`✅ ZIP: Finished sending all ${totalChunks} chunks`);
              } else {
                // Single chunk - send normally
                send({
                  type: "create-animated-frames-zip",
                  content: { frames: framesToProcess },
                });
              }
            } else {
              console.warn("No frames available for ZIP export");
              isPrinting = false;
              isExportingFrames = false;
              currentExportType = "";
              currentExportPhase = "";
              exportStatusMessage = "";
              exportStartTime = 0;
              progressHistory = [];
              zipBtn.disabled = false;
              triggerRender();
            }
          });
        } catch (error) {
          console.error("Error exporting ZIP:", error);
          isPrinting = false;
          isExportingFrames = false;
          currentExportType = "";
          currentExportPhase = "";
          exportStatusMessage = "";
          exportStartTime = 0;
          progressHistory = [];
          zipBtn.disabled = false;
          triggerRender();
        }

        synth({
          type: "sine",
          tone: 900,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.005,
        });
      },
    });

    // POST button - Upload tape to cloud (ZIP + MongoDB + ATProto)
    postBtn?.act(e, {
      push: async () => {
        // If tape was already posted, button is disabled - do nothing
        if (postedTapeCode) {
          return;
        }
        
        if (isPostingTape) return; // Prevent double-posting

        // The review screen prepares and privately uploads this tape in the
        // background. Done either finalizes immediately or waits for only the
        // unfinished tail of that work.
        if (tapeDraftState === "ready") {
          isPostingTape = true;
          isPrinting = true;
          currentExportType = "post";
          exportStatusMessage = "FINALIZING TAPE";
          postBtn.disabled = true;
          finalizeTapeDraft(send);
          triggerRender();
          return;
        }
        if (tapeDraftState === "preparing" || tapeDraftState === "uploading") {
          finalizeWhenReady = true;
          isPostingTape = true;
          isPrinting = true;
          currentExportType = "post";
          exportStatusMessage = "FINISHING PRE-UPLOAD";
          postBtn.disabled = true;
          triggerRender();
          return;
        }
        
        isPostingTape = true;
        isPrinting = true;
        currentExportType = "post";
        currentExportPhase = "preparing";
        exportStatusMessage = "PREPARING TAPE";
        printProgress = 0.01;
        exportStartTime = performance.now();
        progressHistory = [];
        postBtn.disabled = true;
        triggerRender();
        
        // Initialize tape progress for red overlay mode
        if (!useExtendedProgressBar) {
          rec.tapeProgress = 0.01;
        }
        
        try {
          // Request frames from the recording system for tape posting
          rec.requestFrames(async (frameData) => {
            if (frameData.video?.blob) {
              // Camera clips are already browser-encoded MP4s. Upload the
              // same compressed bytes used for review; no frame ZIP or
              // client-side transcode is needed.
              tapeBytes = frameData.video.blob.size;
              exportStatusMessage = `UPLOADING ${(tapeBytes / 1024 / 1024).toFixed(1)} MB`;
              currentExportPhase = "uploading";
              send({
                type: "upload-video-tape",
                content: {
                  data: frameData.video.blob,
                  mime: frameData.video.mime,
                  duration: frameData.video.duration,
                  source: "web-camera",
                  callback: "tape:posted",
                },
              });
            } else if (frameData.frames && frameData.frames.length > 0) {
              // Convert frames to format expected by create-and-post-tape
              const frameRecord = [];
              
              frameData.frames.forEach((frame, index) => {
                const [timestamp, imageData, penData] = frame;
                
                // Calculate duration until next frame
                let duration = 16.67; // Default ~60fps
                if (index < frameData.frames.length - 1) {
                  const nextTimestamp = frameData.frames[index + 1][0];
                  duration = Math.max(10, nextTimestamp - timestamp);
                }
                
                frameRecord.push({
                  timestamp,
                  duration,
                  width: imageData.width,
                  height: imageData.height,
                  data: imageData.data
                });
              });
              
              // Send frames in chunks to avoid memory issues
              const CHUNK_SIZE = 500;
              const totalFrames = frameRecord.length;
              const totalChunks = Math.ceil(totalFrames / CHUNK_SIZE);
              
              if (totalChunks > 1) {
                console.log(`📦 POST: Sending ${totalFrames} processed frames in ${totalChunks} chunks`);
                
                send({
                  type: "create-and-post-tape",
                  content: {
                    frames: frameRecord.slice(0, CHUNK_SIZE),
                    piece: "video",
                    rawAudio: frameData.rawAudio,
                    chunkIndex: 0,
                    totalChunks: totalChunks,
                    totalFrames: totalFrames
                  }
                });
                
                for (let i = 1; i < totalChunks; i++) {
                  const start = i * CHUNK_SIZE;
                  const end = Math.min(start + CHUNK_SIZE, totalFrames);
                  const chunk = frameRecord.slice(start, end);
                  
                  await new Promise(resolve => setTimeout(resolve, 10));
                  
                  send({
                    type: "create-and-post-tape-chunk",
                    content: { 
                      frames: chunk,
                      chunkIndex: i,
                      totalChunks: totalChunks
                    },
                  });
                }
                
                console.log(`✅ POST: Finished sending all ${totalChunks} chunks`);
              } else {
                // Send to bios for ZIP creation AND upload
                send({
                  type: "create-and-post-tape",
                  content: {
                    frames: frameRecord,
                    piece: "video",
                    rawAudio: frameData.rawAudio
                  }
                });
              }
              
              // Note: isPrinting will be reset by tape:posted callback
            } else {
              isPrinting = false;
              currentExportType = "";
              postBtn.disabled = false;
              triggerRender();
              isPostingTape = false;
            }
            
          });
        } catch (error) {
          console.error("Error posting tape:", error);
          isPostingTape = false;
          isPrinting = false;
          currentExportType = "";
          postBtn.disabled = false;
          triggerRender();
        }
        
      },
    });

    // Hidden export options - keeping action handlers for future use
    /*
    // Export WebP animation
    webpBtn?.act(e, {
      down: () => {
        synth({
          type: "sine",
          tone: 600,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.001,
        });
      },
      push: async () => {
        isExportingWebP = true;
        isPrinting = true; // Show progress bar
        currentExportType = "webp"; // Set export type
        webpBtn.disabled = true;
        
        // Initialize tape progress for red overlay mode
        if (!useExtendedProgressBar) {
          rec.tapeProgress = 0;
        }
        
        try {
          // Request frames from the recording system
          rec.requestFrames(async (frameData) => {
            if (frameData.frames && frameData.frames.length > 0) {
              
              // Send request to main thread for WebP creation
              const success = await createAnimatedWebP(frameData.frames, send);
              
              if (success) {
                // Reset flags since WebP creation happens asynchronously in main thread
                isPrinting = false;
                currentExportType = "";
              } else {
                console.warn("Failed to send WebP creation request");
                isPrinting = false;
                currentExportType = "";
              }
            } else {
              console.warn("No frames available for export");
              // Reset flags if no frames available
              isPrinting = false;
              currentExportType = "";
            }
            
            isExportingWebP = false;
            webpBtn.disabled = false;
          });
        } catch (error) {
          console.error("Error exporting WebP:", error);
          isExportingWebP = false;
          isPrinting = false;
          currentExportType = "";
          webpBtn.disabled = false;
        }
        
        synth({
          type: "sine",
          tone: 800,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.005,
        });
      },
    });

    // Export animated WebP file (not ZIP)
    animWebpBtn?.act(e, {
      down: () => {
        synth({
          type: "sine",
          tone: 500,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.001,
        });
      },
      push: async () => {
        isExportingAnimWebP = true;
        isPrinting = true; // Show progress bar
        currentExportType = "animwebp"; // Set export type
        animWebpBtn.disabled = true;
        
        // Initialize tape progress for red overlay mode
        if (!useExtendedProgressBar) {
          rec.tapeProgress = 0;
        }
        
        try {
          // Request frames from the recording system
          rec.requestFrames(async (frameData) => {
            if (frameData.frames && frameData.frames.length > 0) {
              
              // Apply frame reduction for very long recordings
              let framesToProcess = frameData.frames;
              const MAX_FRAMES_FOR_WEBP = 1500; // Increased limit - WebP is more efficient than GIF
              
              if (frameData.frames.length > MAX_FRAMES_FOR_WEBP) {
                const skipRatio = frameData.frames.length / MAX_FRAMES_FOR_WEBP;
                framesToProcess = [];
                for (let i = 0; i < frameData.frames.length; i += skipRatio) {
                  framesToProcess.push(frameData.frames[Math.floor(i)]);
                }
                framesToProcess = framesToProcess.slice(0, MAX_FRAMES_FOR_WEBP);
              }
              
              // Process frames
              const processedFrames = framesToProcess.map((frame, index) => {
                const [timestamp, imageData, penData] = frame;
                let duration = 100; // Default 100ms
                
                if (index < framesToProcess.length - 1) {
                  const nextTimestamp = framesToProcess[index + 1][0];
                  duration = Math.max(10, nextTimestamp - timestamp);
                }
                
                return {
                  timestamp: timestamp,
                  originalTimestamp: timestamp,
                  duration: duration,
                  width: imageData.width,
                  height: imageData.height,
                  data: imageData.data
                };
              });

              // Send frames in chunks to avoid memory issues
              const CHUNK_SIZE = 500;
              const totalFrames = processedFrames.length;
              const totalChunks = Math.ceil(totalFrames / CHUNK_SIZE);
              
              if (totalChunks > 1) {
                console.log(`📦 WebP: Sending ${totalFrames} processed frames in ${totalChunks} chunks`);
                
                send({
                  type: "create-animated-webp-only",
                  content: {
                    frames: processedFrames.slice(0, CHUNK_SIZE),
                    chunkIndex: 0,
                    totalChunks: totalChunks,
                    totalFrames: totalFrames
                  }
                });
                
                for (let i = 1; i < totalChunks; i++) {
                  const start = i * CHUNK_SIZE;
                  const end = Math.min(start + CHUNK_SIZE, totalFrames);
                  const chunk = processedFrames.slice(start, end);
                  
                  await new Promise(resolve => setTimeout(resolve, 10));
                  
                  send({
                    type: "create-animated-webp-only-chunk",
                    content: { 
                      frames: chunk,
                      chunkIndex: i,
                      totalChunks: totalChunks
                    },
                  });
                }
                
                console.log(`✅ WebP: Finished sending all ${totalChunks} chunks`);
              } else {
                send({
                  type: "create-animated-webp-only",
                  content: { frames: processedFrames }
                });
              }
              
              // Reset flags since animated WebP creation happens asynchronously in main thread
              isPrinting = false;
              currentExportType = "";
            } else {
              // Reset flags if no frames available
              isPrinting = false;
              currentExportType = "";
            }
            
            isExportingAnimWebP = false;
            animWebpBtn.disabled = false;
          });
        } catch (error) {
          console.error("Error exporting animated WebP:", error);
          isExportingAnimWebP = false;
          isPrinting = false;
          currentExportType = "";
          animWebpBtn.disabled = false;
        }
        
        synth({
          type: "sine",
          tone: 800,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.005,
        });
      },
    });

    // Export APNG file (animated PNG)
    apngBtn?.act(e, {
      down: () => {
        synth({
          type: "sine",
          tone: 450,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.001,
        });
      },
      push: async () => {
        isExportingAPNG = true;
        isPrinting = true; // Show progress bar
        currentExportType = "apng"; // Set export type
        apngBtn.disabled = true;
        
        // Initialize tape progress for red overlay mode
        if (!useExtendedProgressBar) {
          rec.tapeProgress = 0;
        }
        
        
        try {
          // Request frames from the recording system
          rec.requestFrames(async (frameData) => {
            if (frameData.frames && frameData.frames.length > 0) {
              
              // Apply frame reduction for very long recordings
              let framesToProcess = frameData.frames;
              const MAX_FRAMES_FOR_APNG = 1000; // Increased limit for APNG
              
              if (frameData.frames.length > MAX_FRAMES_FOR_APNG) {
                const skipRatio = frameData.frames.length / MAX_FRAMES_FOR_APNG;
                framesToProcess = [];
                for (let i = 0; i < frameData.frames.length; i += skipRatio) {
                  framesToProcess.push(frameData.frames[Math.floor(i)]);
                }
                framesToProcess = framesToProcess.slice(0, MAX_FRAMES_FOR_APNG);
              }
              
              // Process frames
              const processedFrames = framesToProcess.map((frame, index) => {
                const [timestamp, imageData, penData] = frame;
                let duration = 100; // Default 100ms
                
                if (index < framesToProcess.length - 1) {
                  const nextTimestamp = framesToProcess[index + 1][0];
                  duration = Math.max(10, nextTimestamp - timestamp);
                }
                
                return {
                  timestamp: timestamp,
                  originalTimestamp: timestamp,
                  duration: duration,
                  width: imageData.width,
                  height: imageData.height,
                  data: imageData.data
                };
              });

              // Send frames in chunks to avoid memory issues
              const CHUNK_SIZE = 500;
              const totalFrames = processedFrames.length;
              const totalChunks = Math.ceil(totalFrames / CHUNK_SIZE);
              
              if (totalChunks > 1) {
                console.log(`📦 APNG: Sending ${totalFrames} processed frames in ${totalChunks} chunks`);
                
                send({
                  type: "create-single-animated-apng",
                  content: {
                    frames: processedFrames.slice(0, CHUNK_SIZE),
                    chunkIndex: 0,
                    totalChunks: totalChunks,
                    totalFrames: totalFrames
                  }
                });
                
                for (let i = 1; i < totalChunks; i++) {
                  const start = i * CHUNK_SIZE;
                  const end = Math.min(start + CHUNK_SIZE, totalFrames);
                  const chunk = processedFrames.slice(start, end);
                  
                  await new Promise(resolve => setTimeout(resolve, 10));
                  
                  send({
                    type: "create-single-animated-apng-chunk",
                    content: { 
                      frames: chunk,
                      chunkIndex: i,
                      totalChunks: totalChunks
                    },
                  });
                }
                
                console.log(`✅ APNG: Finished sending all ${totalChunks} chunks`);
              } else {
                send({
                  type: "create-single-animated-apng",
                  content: { frames: processedFrames }
                });
              }
              
              // Reset flags since APNG creation happens asynchronously in main thread
              isPrinting = false;
              currentExportType = "";
            } else {
              // Reset flags if no frames available
              isPrinting = false;
              currentExportType = "";
            }
            
            isExportingAPNG = false;
            apngBtn.disabled = false;
          });
        } catch (error) {
          console.error("Error exporting APNG:", error);
          isExportingAPNG = false;
          isPrinting = false;
          currentExportType = "";
          apngBtn.disabled = false;
        }
        
        synth({
          type: "sine",
          tone: 700,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.005,
        });
      },
    });
    */

    // Hidden Clear button action handler - keeping for future use
    /*
    // Clear cached video button
    clearBtn?.act(e, {
      down: () => {
        synth({
          type: "sine",
          tone: 400,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.001,
        });
      },
      push: () => {
        // Clear the cached video from IndexedDB
        store.delete("tape", "local:db", (result) => {
          if (result.data) {
            console.log("📼 Cleared cached video from IndexedDB");
            // Also clear any playback state
            rec.unpresent();
            // Reset the printed flag so we can generate a new video
            printed = false;
          }
        });
        
        synth({
          type: "sine",
          tone: 300,
          attack: 0.1,
          decay: 0.99,
          volume: 0.75,
          duration: 0.005,
        });
      },
    });
    */

  }

  if (!rec.printing && !isPrinting) {
    const anyButtonDown =
      postBtn?.down || 
      mp4Btn?.down || 
      gifBtn?.down || 
      zipBtn?.down;
    
    // ⌨️ Spacebar is the only pause — touch never pauses, but a deliberate
    // keypress can still halt and resume the tape.
    // Reset clears performance state; only spacebar toggles pause.
    if (e.is("keyboard:down:space") && rec.presenting) {
      resetScratch(send);
      if (rec.playing) rec.pause();
      else rec.play();
      triggerRender();
      return;
    }

    // A bend always releases to the selected direction. R explicitly flips it.
    if (deckMode && !isMp4Tape && rec.presenting && e.is("keyboard:down:r") && !e.repeat &&
        !timeDrag && !pitchDrag && !stickTime && !stickPitch && !isScrubbing) {
      deckDirection *= -1;
      scrubAudioSpeed = null;
      send({type:"recorder:present:seek", content:{releaseDrive:true, direction:deckDirection, elastic:true}});
      triggerRender();
      return;
    }

    // 🎛️ Deck keys, Pioneer-style: ← → beat-jump the tape (audio included);
    // holding ↑ chop-repeats a quarter beat, ↓ an eighth — release to run on.
    if (rec.presenting && tapeInfo?.totalDuration) {
      const dur = tapeInfo.totalDuration;
      const beatFrac = BEAT_SEC / dur;
      // Quantized jump: land exactly ON a beat line, not a beat's-width
      // from wherever the head happened to sit — like a DJ's hot cue,
      // always musically placed.
      const beatJump = (beats) => {
        ensureDriven(rec, send);
        let p = (Math.round(scrubCurrentProgress / beatFrac) + beats) * beatFrac;
        p = ((p % 1) + 1) % 1;
        scrubCurrentProgress = p;
        send({
          type: "recorder:present:seek",
          content: { progress: p, speedScrub: true },
        });
        send({ type: "tape:audio-pos", content: p });
        triggerRender();
      };
      // Quantized chop: the stutter slice snaps to its own subdivision
      // grid (a 1/4-beat chop loops a real 1/4-beat cell of the bar), so
      // held chops are always in time instead of smearing off-grid.
      const startChop = (fraction) => {
        if (chopActive) return;
        ensureDriven(rec, send);
        chopActive = fraction;
        const len = (fraction * BEAT_SEC) / dur;
        chopStart = Math.floor(scrubCurrentProgress / len) * len;
        send({ type: "tape:audio-pos", content: chopStart });
      };
      if (e.is("keyboard:down:arrowleft")) beatJump(-1);
      if (e.is("keyboard:down:arrowright")) beatJump(1);
      if (e.is("keyboard:down:arrowup")) startChop(0.25);
      if (e.is("keyboard:down:arrowdown")) startChop(0.125);
      if (e.is("keyboard:up:arrowup") || e.is("keyboard:up:arrowdown")) {
        chopActive = 0;
      }

    }

    // 🖱️ Two-finger scroll scrubs directly — no tap-drag needed. Wheel
    // deltas bend the rate; when the gesture stops it springs back to 1×.
    if (e.is("scroll") && rec.presenting) {
      if (deckMode && !scrollScrubbing && !wheelPitchUntil) {
        gripX = (pen?.x ?? screen.width / 2) / Math.max(1, screen.width - 1);
        gripY = (pen?.y ?? screen.height / 2) / Math.max(1, timeline?.top ?? screen.height);
      }
      if (deckMode && crossedBendThreshold(e.y || 0, e.x || 0)) {
        pitchReturn = undefined;
        if (!wheelPitchUntil) pitchSemitones = 12 * Math.log2(Math.max(.5, rec.audiblePitch || 1));
        wheelPitchUntil = performance.now() + 100;
        setDeckPitch(pitchSemitones - e.y * .25, send);
        reachY = -pitchSemitones / 24;
        triggerRender();
      }
      const d = deckMode ? e.x || 0 : e.x || e.y || 0;
      if (d && (!deckMode || crossedBendThreshold(d, e.y || 0))) {
        if (!isScrubbing) {
          if (deckMode) { gripX = .5; wheelTravel = (pen?.x ?? screen.width / 2) - screen.width / 2; }
          inertiaActive = false;
          brakeHolding = false;
          brakeResume = false;
          wheelActive = false;
          if (!sustained) {
            scrubCurrentProgress =
              rec.presentProgress || scrubCurrentProgress || 0;
          }
          sustained = false;
          isScrubbing = true;
          scrollScrubbing = true;
          if (!rec.playing) rec.play();
          send({
            type: "recorder:present:seek",
            content: { progress: scrubCurrentProgress, speedScrub: true, scrubbing: true },
          });
        }
        scrubMoved = true;
        // Expressive range: two-finger scroll can push way past the drag's
        // reach — up to ±24×.
        if (deckMode) {
          wheelTravel += d;
          timeReturn = undefined;
          reachX = wheelTravel / Math.max(1, screen.width);
          scrubSpeed = tapeTransportRate(2 * reachX);
        } else scrubSpeed = Math.max(-24, Math.min(24, scrubSpeed * 0.6 - d * 0.35));
        lastScrollAt = performance.now();
        nudgeTapeAudioSpeed(send, scrubSpeed, {spatial:deckMode});
        triggerRender();
      }
    }

    if (!anyButtonDown && !isPrinting && !isPostingTape && rec.presenting) {
      ensureScrubStripButton(ui, screen, true);
      scrubStripBtn?.act(e, {
        down: () => {
          if (synthAuto) console.log(`🧪 STRIP DOWN fired (e.type=${e.type})`);
          timeDrag = pitchDrag = false;
          downY = e.preciseY ?? e.y;
          gripX = (e.preciseX ?? e.x) / Math.max(1, screen.width - 1);
          gripY = downY / Math.max(1, (timeline?.top ?? screen.height) - 1);
          reachX = reachY = 0;
          timeReturn = pitchReturn = undefined;
          downPitch = 12 * Math.log2(Math.max(.5, rec.audiblePitch || 1));
          scrubMoved = false;
          isScrubbing = false;
          inertiaActive = false;
          brakeHolding = false;
          tapDipTime = -1;
          holdTime = 0;
          flickVel = 0;
          scratchVelocity = 0;
          lastScratchEventAt = performance.now();
          elasticAnchorX = penX = e.preciseX ?? e.x ?? null;
          // 🅿️ A parked, spinning, or ramping rate survives a new touch:
          // the gesture starts FROM it — so you can grab a fast wheel and
          // drag it slower — and returns TO it.
          const carrying =
            sustained || wheelActive || brakeResume || scrollScrubbing;
          brakeResume = false;
          scrollScrubbing = false;
          wheelActive = false;
          resumeTarget = deckMode ? rec.audibleRate ?? deckDirection : carrying ? scrubSpeed : deckDirection;
          // ✊ Grabbing the tape holds it — the drag is anchored at 0×, so
          // a still finger means a still tape and displacement is motion.
          if (!carrying) {
            scrubCurrentProgress = rec.presentProgress || 0;
            scrubSpeed = deckMode ? resumeTarget : 0;
          }
          scrubAudioSpeed = null;
          stickyGrabProgress = scrubCurrentProgress; // Pin origin for sticky drag
          stickyTargetProgress = null;
        },
        scrub: () => {
          const x = e.preciseX ?? e.x;
          if (x === undefined) return;
          if (deckMode) {
            const dx = x - elasticAnchorX, dy = (e.preciseY ?? e.y) - downY;
            pitchDrag ||= crossedBendThreshold(dy, dx, 2);
            timeDrag ||= crossedBendThreshold(dx, dy, 1);
            if (pitchDrag) {
              wheelPitchUntil = 0;
              reachY = dy / Math.max(1, (timeline?.top ?? screen.height) - 1);
              if (brakeHolding && !timeDrag) {
                brakeHolding = isScrubbing = false;
                sustained = true;
              }
              scrubMoved = true;
              setDeckPitch(downPitch - dy * 24 / Math.max(1, screen.height), send);
              triggerRender();
            }
            if (!timeDrag) return;
            gripX = .5;
            reachX = Math.max(-.5, Math.min(.5, x / Math.max(1, screen.width) - .5));
          }
          if (brakeHolding) {
            if (deckMode) {
              scrubCurrentProgress = rec.presentProgress || 0;
              scrubSpeed = rec.audibleRate ?? 0;
            }
            stickyGrabProgress = scrubCurrentProgress;
            // Lift the brake without resetting the sounding head or its velocity.
            brakeHolding = false;
            if (!deckMode) elasticAnchorX = penX ?? x;
          }
          if (elasticAnchorX === null) elasticAnchorX = x;
          if (!isScrubbing) {
            isScrubbing = true;
            sustained = false; // The finger owns the rate while it's down
            // STAMPLE-like: start a live source so drag can bend audio immediately.
            if (!rec.playing) rec.play();
            if (!deckMode) send({ type: "tape:audio-pos", content: scrubCurrentProgress });
            send({
              type: "recorder:present:seek",
              content: { progress: scrubCurrentProgress, speedScrub: true, scrubbing: true },
            });
          }
          // ✊📌 The grabbed tape is PINNED to the hand: a full screen
          // width of drag covers the same time on every tape — no
          // elastic slide. (Sim closes the gap each tick; release inertia
          // is where slip lives.)
          const dx = x - elasticAnchorX;
          const eventAt = performance.now();
          const priorX = penX ?? x;
          const eventDt = Math.max(
            1 / 240,
            e.inputInterval > 0 ? e.inputInterval : (eventAt - lastScratchEventAt) / 1000,
          );
          const instantVelocity = scratchRateFromMotion(
            x - priorX,
            eventDt,
            screen.width,
          );
          scratchVelocity = smoothScratchRate(scratchVelocity, instantVelocity, eventDt);
          flickVel = scratchVelocity;
          lastScratchEventAt = eventAt;
          penX = x;
          if (Math.abs(dx) > 2) scrubMoved = true;
          if (deckMode) {
            // Position controls velocity; the sounding read head stays on its tape.
            scrubSpeed = tapeTransportRate(2 * reachX);
            nudgeTapeAudioSpeed(send, scrubSpeed, {spatial:true});
            triggerRender();
            return;
          }
          let sp = stickyGrabProgress + scratchProgressDelta(
            dx,
            screen.width,
            tapeInfo?.totalDuration || 10,
          );
          sp = ((sp % 1) + 1) % 1;
          stickyTargetProgress = sp;
          triggerRender();
        },
        up: () => {
          if (pitchDrag) releaseDeckPitch(send);
          if (timeDrag) releaseTimeString();
          timeDrag = pitchDrag = false;
          if (stickyTargetProgress !== null) {
            scrubCurrentProgress = stickyTargetProgress;
            if (!deckMode) send({ type: "tape:audio-pos", content: scrubCurrentProgress });
            stickyTargetProgress = null;
          }
          if (!isScrubbing) return true;
          const releaseIdle = Math.max(
            0,
            (performance.now() - lastScratchEventAt) / 1000 - 0.04,
          );
          flickVel *= Math.exp(-releaseIdle * 22);
          scratchVelocity = flickVel;
          isScrubbing = false;
          elasticAnchorX = null;
          const thrown = Math.max(
            -24,
            Math.min(24, flickVel * (1 + FLICK_KICK)),
          );
          if (deckMode) {
            brakeHolding = false;
            sustained = true;
          } else if (brakeHolding) {
            // 🖐️ Brake release: spin back up to the pre-gesture rate.
            brakeHolding = false;
            brakeResume = true;
          } else if (
            Math.abs(flickVel) > FLICK_THRESHOLD &&
            Math.abs(thrown) >= 1
          ) {
            // 🎰 Flick: the platter runs free with the throw's momentum,
            // then eases to 1× without changing the throw's direction.
            scrubSpeed = thrown;
            resumeTarget = directionalCruiseTarget(scrubSpeed, flickVel);
            driveDirection = resumeTarget;
            nudgeTapeAudioSpeed(send, scrubSpeed);
            wheelActive = true;
            sustained = false;
            slowParked = false;
          } else {
            // 🅿️ Release parks where you left it. Near 1× it pins to
            // exactly 1 — the scrub drive at 1.0 IS normal playback, so
            // there's no handoff and no jump, ever. 🐢 Below 1× the rate
            // HOLDS; above 1× the bearing glide brings it home to 1×.
            if (releaseIdle > 0.08) scrubSpeed = 0;
            if (Math.abs(scrubSpeed - 1) < PARK_SNAP) scrubSpeed = 1;
            slowParked = Math.abs(scrubSpeed) < 1;
            driveDirection = directionalCruiseTarget(scrubSpeed);
            sustained = true;
            nudgeTapeAudioSpeed(send, scrubSpeed);
          }
          triggerRender();
          return true;
        },
        cancel: () => {
          if (pitchDrag) releaseDeckPitch(send);
          if (timeDrag) releaseTimeString();
          timeDrag = pitchDrag = false;
          if (!isScrubbing) return;
          isScrubbing = false;
          inertiaActive = false;
          brakeHolding = false;
          brakeResume = false;
          wheelActive = false;
          sustained = false;
          slowParked = false;
          elasticAnchorX = null;
          scrubSpeed = 0;
          if (deckMode) {
            scrubAudioSpeed = null;
            send({type:"recorder:present:seek", content:{releaseDrive:true, direction:deckDirection, elastic:true}});
            triggerRender();
            return;
          }
          nudgeTapeAudioSpeed(send, 1);
          send({
            type: "recorder:present:seek",
            content: { progress: scrubCurrentProgress, scrubEnd: true },
          });
          // Pause disabled — the tape always rolls.
          triggerRender();
        },
        push: () => {
          if (scrubMoved || isScrubbing || inertiaActive || wheelActive) return;
          if (rec.playbackSource?.controls === "wrist") {
            resetScratch(send);
            send({ type: "recorder:present:seek", content: { progress: rec.presentProgress, scrubEnd: true } });
            if (rec.playing) rec.pause();
            else rec.play();
            triggerRender();
            return;
          }
          if (hasAudioContext && audioContextState === "suspended") {
            handleAudioContextAndPlay(sound, rec, triggerRender);
            return;
          }
          // 👇 A single tap dips the platter: the rate sags toward 0 and
          // springs back — from and to the parked rate if one is set.
          // (Pause stays on spacebar only.)
          if (!rec.playing) rec.play();
          dipBase = sustained ? scrubSpeed : deckMode ? deckDirection : 1;
          sustained = false;
          tapDipTime = 0;
          inertiaActive = false;
          brakeResume = false;
          if (deckMode || dipBase === 1) scrubCurrentProgress = rec.presentProgress || 0;
          scrubSpeed = dipBase;
          send({
            type: "recorder:present:seek",
            content: { progress: scrubCurrentProgress, speedScrub: true, scrubbing: true },
          });
          triggerRender();
        },
      });
    }
  }
}

// 🚧 Signal (Handles messages from the system)
function signal(content) {
  console.log("🎯 Video piece received signal:", content);
  if (content === "recorder:transcoding-done") {
    console.log("🎯 Received transcoding-done signal - completing export");
    
    // Determine which export type just completed
    const completedType = currentExportType || "gif";
    const completionMessages = {
      "gif": "GIF COMPLETED!",
      "video": "MP4 COMPLETED!",
      "frames": "ZIP COMPLETED!",
      "post": "TAPE POSTED!",
      "webp": "WEBP COMPLETED!",
      "animwebp": "ANIMATED WEBP COMPLETED!",
      "apng": "APNG COMPLETED!"
    };
    
    // Show completion message
    completionMessage = completionMessages[completedType] || "EXPORT COMPLETED!";
    completionMessageTimer = 180;
    
    // Reset all export state
    isPrinting = false;
    isExportingGIF = false;
    isExportingFrames = false;
    isExportingWebP = false;
    isExportingAnimWebP = false;
    isExportingAPNG = false;
    isPostingTape = false;
    currentExportType = "";
    currentExportPhase = "";
    exportStatusMessage = "";
    exportStartTime = 0;
    progressHistory = [];
    printProgress = 0;
    
    // Re-enable all buttons
    if (postBtn) postBtn.disabled = false;
    if (gifBtn) gifBtn.disabled = false;
    if (mp4Btn) mp4Btn.disabled = false;
    if (zipBtn) zipBtn.disabled = false;
    
    requestPaint();
  }
}

// 🎯 act (also handles system messages via event.is)
function handleSystemMessage({ event: e, rec, needsPaint, jump }) {
  if (debug) {
    console.log("🎯 Video piece received system event:", e.type, "- isPostingTape:", isPostingTape, e);
  }
  
  if (typeof needsPaint === "function") {
    requestPaint = needsPaint;
  }
  const completeExport = (type, message) => {
    const label = message ?? `${(type || "export").toUpperCase()} COMPLETED!`;
    completionMessage = label;
    completionMessageTimer = 180;
    isPrinting = false;
    isExportingGIF = false;
    isExportingFrames = false;
    isExportingWebP = false;
    isExportingAnimWebP = false;
    isExportingAPNG = false;
    isPostingTape = false;
    currentExportType = "";
    currentExportPhase = "";
    exportStatusMessage = "";
    exportStartTime = 0;
    progressHistory = [];
    if (postBtn) postBtn.disabled = false;
    if (gifBtn) gifBtn.disabled = false;
    if (mp4Btn) mp4Btn.disabled = false;
    if (zipBtn) zipBtn.disabled = false;
    requestPaint();
    printProgress = 0;
    if (!useExtendedProgressBar && rec) {
      rec.tapeProgress = 0;
    }
  };

  if (e.is("recorder:compact")) {
    if (debug) console.log("🎥 compact:", JSON.stringify(e.content));
    if (typeof e.content?.bytes === "number") tapeBytes = e.content.bytes;
    requestPaint();
    return true;
  }
  
  // Handle upload progress (from 90% to 100% as file uploads)
  if (e.is("upload:progress")) {
    if (debug) console.log("📤 Upload progress:", e.content);
    
    // Map upload progress from 0-1 to 90-100% of overall progress
    // Transcode goes 0-90%, upload goes 90-100%
    const uploadProgress = typeof e.content === "number" ? e.content : 0;
    printProgress = 0.9 + (uploadProgress * 0.1); // 90% + (0-10%)
    
    if (debug) console.log(`📊 Upload progress: ${Math.floor(uploadProgress * 100)}% -> Overall: ${Math.floor(printProgress * 100)}%`);
    
    requestPaint();
    return true;
  }

  if (e.is("tape:draft-progress")) {
    tapeDraftState = "uploading";
    if (finalizeWhenReady) {
      printProgress = 0.9 + Math.max(0, Math.min(1, e.content || 0)) * 0.05;
      requestPaint();
    }
    return true;
  }

  if (e.is("tape:draft-ready")) {
    tapeDraft = e.content;
    tapeDraftState = "ready";
    if (finalizeWhenReady) {
      exportStatusMessage = "FINALIZING TAPE";
      finalizeTapeDraft(apiSend);
    }
    requestPaint();
    return true;
  }

  if (e.is("tape:draft-error")) {
    console.warn("📌 Tape pre-upload failed; Done will use the normal path:", e.content);
    tapeDraft = null;
    tapeDraftState = "error";
    if (finalizeWhenReady) {
      finalizeWhenReady = false;
      isPostingTape = false;
      isPrinting = false;
      currentExportType = "";
      currentExportPhase = "";
      exportStatusMessage = "";
      printProgress = 0;
      if (postBtn) postBtn.disabled = false;
      completionMessage = "PRE-UPLOAD FAILED — TAP DONE TO RETRY";
      completionMessageTimer = 180;
    }
    requestPaint();
    return true;
  }
  
  // Handle tape:posted callback (successful tape upload)
  if (e.is("tape:posted")) {
    if (tapeRequest) return true; // An earlier upload can finish during playback.
    if (debug) console.log("✅ Tape posted successfully:", e.content);
    
    const { code, slug } = e.content || {};
    
    // Store the code for HUD label display
    postedTapeCode = code;
    tapeDraft = null;
    tapeDraftState = "idle";
    finalizeWhenReady = false;
    
    // Complete the export flow (sets progress to 100%)
    completeExport("post", code ? `POSTED! !${code}` : "POSTED!");
    
    if (debug) console.log(`📼 Tape posted: code=!${code}, slug=${slug}`);
    if (debug) console.log(`📼 POST button will show "POSTED" (disabled), HUD will show !${code}`);
    
    requestPaint(); // Force repaint to show new button state
    
    return true;
  }
  
  // Handle tape:post-error callback (failed tape upload)
  if (e.is("tape:post-error")) {
    console.error("❌ Tape post error:", e.content);
    
    isPrinting = false;
    isPostingTape = false;
    finalizeWhenReady = false;
    // Keep an uploaded draft available when finalization fails.
    if (tapeDraftState === "finalizing") tapeDraftState = "ready";
    currentExportType = "";
    currentExportPhase = "";
    exportStatusMessage = "";
    printProgress = 0;
    if (postBtn) postBtn.disabled = false;
    if (gifBtn) gifBtn.disabled = false;
    if (mp4Btn) mp4Btn.disabled = false;
    if (zipBtn) zipBtn.disabled = false;
    
    completionMessage = "POST FAILED";
    completionMessageTimer = 180; // 3 seconds at 60fps
    
    requestPaint();
    
    return true;
  }
  
  // Handle detailed export status messages
  if (e.is("recorder:export-status")) {
    if (debug) console.log("🎯 Video piece received status:", e.content);
    
    if (e.content?.message) {
      exportStatusMessage = e.content.message;
    }
    
    if (e.content?.phase) {
      currentExportPhase = e.content.phase;
    }
    requestPaint();
    
    return true;
  }

  // Handle export progress updates for all export types
  if (e.is("recorder:export-progress") || e.is("recorder:transcode-progress")) {
    if (debug) console.log("🎯 Video piece received progress:", e.is("recorder:export-progress") ? "export-progress" : "transcode-progress", e);
    if (debug) console.log("🎯 Current export state - isPrinting:", isPrinting, "isPostingTape:", isPostingTape, "isExportingGIF:", isExportingGIF, "currentExportType:", currentExportType);
    
    if (e.progress !== undefined || (e.is("recorder:transcode-progress") && typeof e.content === "number")) {
      // Handle both message formats: {progress, type} and direct number content
      const progress = e.progress !== undefined ? e.progress : (typeof e.content === "object" ? e.content.progress : e.content);
      const exportType = e.is("recorder:export-progress")
        ? (e.content?.type || currentExportType || "gif")
        : currentExportType || "video"; // For export-progress, fall back to current export type
      
      if (debug) console.log("🎯 Processing progress update:", progress, "for type:", exportType);
      
      // Update status message if provided
      if (e.message || e.content?.message) {
        exportStatusMessage = e.message || e.content.message;
      }
      if (e.phase || e.content?.phase) {
        currentExportPhase = e.phase || e.content.phase;
      }
      
      const isValidExport = 
        (exportType === "gif" && isExportingGIF) ||
        (exportType === "webp" && isExportingWebP) ||
        (exportType === "animwebp" && isExportingAnimWebP) ||
        (exportType === "apng" && isExportingAPNG) ||
        (exportType === "frames" && isExportingFrames) ||
        (exportType === "video" && isPrinting) ||
        (exportType === "post" && (isPrinting || isPostingTape)) ||
        // Handle transcode progress for any active export
        (e.is("recorder:transcode-progress") && (isPrinting || isPostingTape || isExportingGIF || isExportingWebP || isExportingAnimWebP || isExportingAPNG || isExportingFrames));
        
      if (debug) console.log("🎯 isValidExport check:", isValidExport, "- conditions:", {
        videoAndPrinting: exportType === "video" && isPrinting,
        gifAndExporting: exportType === "gif" && isExportingGIF,
        postAndPosting: exportType === "post" && (isPrinting || isPostingTape),
        transcodeAndAnyExport: e.is("recorder:transcode-progress") && (isPrinting || isPostingTape || isExportingGIF || isExportingWebP || isExportingAnimWebP || isExportingAPNG || isExportingFrames),
        actualExportType: exportType,
        actualIsPostingTape: isPostingTape
      });
        
      if (isValidExport) {
        const oldProgress = printProgress;
        printProgress = progress;
        
        if (debug) console.log(`📊 Export progress updated: ${Math.floor(progress * 100)}% (was ${Math.floor(oldProgress * 100)}%) - type: ${exportType}`);
        
        // Track progress history for ETA calculation
        const now = performance.now();
        if (exportStartTime === 0) {
          exportStartTime = now;
        }
        
        progressHistory.push({ time: now, progress: progress });
        // Keep only recent history (last 10 seconds)
        progressHistory = progressHistory.filter(h => now - h.time < 10000);
        
        if (rec) {
          // Mirror progress into the VHS overlay system so the red tape bar animates
          rec.tapeProgress = Math.min(Math.max(progress, 0.01), 0.999);
        }

        if (debug) console.log(`📊 Export progress: ${Math.floor(progress * 100)}% (${exportType}) - ${exportStatusMessage}`);
        requestPaint();

        if (exportType === "frames" && progress >= 0.999 && isExportingFrames) {
          completeExport("frames", "ZIP COMPLETED!");
          if (typeof rec?.present === "function") {
            rec.present();
          }
        }
      }
    }
    return true;
  }

  // Handle export completion for all export types
  if (e.is("recorder:export-complete")) {
    if (debug) console.log("🎯 Video piece received completion:", e);
    const exportType = e.content?.type; // Get the actual export type from content
    const isValidExportComplete = 
      (exportType === "gif" && isExportingGIF) ||
      (exportType === "webp" && isExportingWebP) ||
      (exportType === "animwebp" && isExportingAnimWebP) ||
      (exportType === "apng" && isExportingAPNG) ||
      (exportType === "frames" && isExportingFrames) ||
      (exportType === "video" && isPrinting);
      
    if (debug) console.log("🎯 Completion validation:", {
      messageType: e.type,
      exportType: exportType,
      isExportingGIF,
      isPrinting,
      isValidExportComplete
    });
      
    if (isValidExportComplete) {
      if (debug) console.log(`✅ ${exportType?.toUpperCase() || "Export"} completed successfully!`, e.content?.filename || "");
      completeExport(exportType, `${exportType?.toUpperCase() || "EXPORT"} COMPLETED!`);
      if (typeof rec?.present === "function") {
        rec.present();
      }
    }
    return true;
  }

  if (
    e.is("recorder:present-progress") ||
    e.is("recorder:present-playing") ||
    e.is("recorder:present-paused") ||
    e.is("recorder:presented") ||
    e.is("recorder:unpresented") ||
    e.is("recorder:rolling:ended") ||
    e.is("recorder:printing:started") ||
    e.is("recorder:printed")
  ) {
    requestPaint();
    return true;
  }

  return false;
}

// 📨 Receive (Handles direct messages from the system)
function receive(e) {
  if (debug) console.log("🎯 Video receive() called with event:", e?.type);
  
  if (!e || typeof e.is !== "function") {
    console.warn("🎯 Event missing or e.is() not a function");
    return false;
  }

  // Worker events may arrive through act() or directly through receive().
  // Both paths must advance the same draft/upload state machine.
  if (
    e.is("tape:draft-progress") || e.is("tape:draft-ready") ||
    e.is("tape:draft-error") || e.is("tape:posted") ||
    e.is("tape:post-error") || e.is("upload:progress")
  ) {
    return handleSystemMessage({ event: e });
  }

  // Handle tape info reply from BIOS
  if (e.is("tape:info-reply")) {
    if (debug) console.log("📼 Received tape info:", e.content);
    tapeInfo = e.content;
    return true;
  }

  // Handle AudioContext state updates from BIOS
  if (e.is("tape:audio-context-state")) {
    if (debug) console.log("🎵 ✅ Video piece received AudioContext state:", e.content);
    audioContextState = e.content?.state || "suspended";
    hasAudioContext = !!e.content?.hasAudio;
    if (debug) console.log(`🎵 ✅ AudioContext state updated: ${audioContextState}, hasAudio: ${hasAudioContext}`);
    return true;
  }

  // Debug: Log all message types to see what we're missing
  if (e.type && e.type.includes("audio") || e.type && e.type.includes("tape")) {
    if (debug) console.log("🎯 🎵 AUDIO/TAPE MESSAGE:", e.type, e);
  }

  // Helper function to complete export and reset UI
  const completeExport = (type, message) => {
    const label = message ?? `${(type || "export").toUpperCase()} COMPLETED!`;
    completionMessage = label;
    completionMessageTimer = 180;
    isPrinting = false;
    isExportingGIF = false;
    isExportingFrames = false;
    isExportingWebP = false;
    isExportingAnimWebP = false;
    isExportingAPNG = false;
    isPostingTape = false;
    currentExportType = "";
    currentExportPhase = "";
    exportStatusMessage = "";
    exportStartTime = 0;
    progressHistory = [];
    printProgress = 0;
    if (postBtn) postBtn.disabled = false;
    if (gifBtn) gifBtn.disabled = false;
    if (mp4Btn) mp4Btn.disabled = false;
    if (zipBtn) zipBtn.disabled = false;
    requestPaint();
  };

  // Handle export completion
  if (e.is("recorder:export-complete")) {
    if (debug) console.log("🎯 Video receive() handling export-complete:", e);
    const exportType = e.content?.type;
    const isValidExportComplete = 
      (exportType === "gif" && isExportingGIF) ||
      (exportType === "webp" && isExportingWebP) ||
      (exportType === "animwebp" && isExportingAnimWebP) ||
      (exportType === "apng" && isExportingAPNG) ||
      (exportType === "frames" && isExportingFrames) ||
      (exportType === "video" && isPrinting);
      
    if (debug) console.log("🎯 Export completion validation:", {
      exportType,
      isExportingGIF,
      isPrinting,
      isValidExportComplete
    });
      
    if (isValidExportComplete) {
      if (debug) console.log(`✅ ${exportType?.toUpperCase() || "Export"} completed in receive()!`, e.content?.filename || "");
      completeExport(exportType, `${exportType?.toUpperCase() || "EXPORT"} COMPLETED!`);
    }
    return true;
  }

  // Handle export progress updates for all export types
  if (e.is("recorder:export-progress") || e.is("recorder:transcode-progress")) {
    if (debug) console.log("🎯 Video piece received progress:", e.is("recorder:export-progress") ? "export-progress" : "transcode-progress", e);
    if (debug) console.log("🎯 Current export state - isPrinting:", isPrinting, "isPostingTape:", isPostingTape, "isExportingGIF:", isExportingGIF, "currentExportType:", currentExportType);
    
    if (e.progress !== undefined || (e.is("recorder:transcode-progress") && typeof e.content === "number")) {
      // Handle both message formats: {progress, type} and direct number content
      const progress = e.progress !== undefined ? e.progress : (typeof e.content === "object" ? e.content.progress : e.content);
      const exportType = e.is("recorder:export-progress")
        ? (e.content?.type || currentExportType || "gif")
        : currentExportType || "video"; // For export-progress, fall back to current export type
      
      if (debug) console.log("🎯 Processing progress update:", progress, "for type:", exportType);
      
      // Update status message if provided
      if (e.message || e.content?.message) {
        exportStatusMessage = e.message || e.content.message;
      }
      if (e.phase || e.content?.phase) {
        currentExportPhase = e.phase || e.content.phase;
      }
      
      const isValidExport = 
        (exportType === "gif" && isExportingGIF) ||
        (exportType === "webp" && isExportingWebP) ||
        (exportType === "animwebp" && isExportingAnimWebP) ||
        (exportType === "apng" && isExportingAPNG) ||
        (exportType === "frames" && isExportingFrames) ||
        (exportType === "video" && isPrinting) ||
        (exportType === "post" && (isPrinting || isPostingTape)) ||
        // Handle transcode progress for any active export
        (e.is("recorder:transcode-progress") && (isPrinting || isPostingTape || isExportingGIF || isExportingWebP || isExportingAnimWebP || isExportingAPNG || isExportingFrames));
        
      if (debug) console.log("🎯 isValidExport check:", isValidExport, "- conditions:", {
        videoAndPrinting: exportType === "video" && isPrinting,
        gifAndExporting: exportType === "gif" && isExportingGIF,
        postAndPosting: exportType === "post" && (isPrinting || isPostingTape),
        transcodeAndAnyExport: e.is("recorder:transcode-progress") && (isPrinting || isPostingTape || isExportingGIF || isExportingWebP || isExportingAnimWebP || isExportingAPNG || isExportingFrames),
        actualExportType: exportType,
        actualIsPostingTape: isPostingTape
      });
        
      if (isValidExport) {
        const oldProgress = printProgress;
        printProgress = progress;
        
        if (debug) console.log(`📊 GIF Export progress: ${Math.floor(progress * 100)}% (printProgress updated from ${Math.floor(oldProgress * 100)}% to ${Math.floor(printProgress * 100)}%) - type: ${exportType}`);
        
        // Track progress history for ETA calculation
        const now = performance.now();
        if (exportStartTime === 0) {
          exportStartTime = now;
        }
        
        progressHistory.push({ time: now, progress: progress });
        // Keep only recent history (last 10 seconds)
        progressHistory = progressHistory.filter(h => now - h.time < 10000);
        
        // Note: rec is not available in receive() context, VHS overlay updates happen through disk.mjs
        // Mirror progress happens via rec.printProgress in disk.mjs handler

        requestPaint();

        if (exportType === "frames" && progress >= 0.999 && isExportingFrames) {
          // Complete frames export
          completionMessage = "ZIP COMPLETED!";
          completionMessageTimer = 180;
          isPrinting = false;
          isExportingFrames = false;
          currentExportType = "";
          exportStatusMessage = "";
          printProgress = 0;
          if (postBtn) postBtn.disabled = false;
          if (gifBtn) gifBtn.disabled = false;
          if (mp4Btn) mp4Btn.disabled = false;
          if (zipBtn) zipBtn.disabled = false;
        }
      }
    }
    return true;
  }
  
  // Handle other recorder events
  if (e.is("recorder:export-status")) {
    if (e.content?.message) {
      exportStatusMessage = e.content.message;
      requestPaint();
    }
    return true;
  }
  
  // Handle tape loading progress events
  if (e.is("tape:download-progress")) {
    if (isLoadingTape) {
      const { progress, receivedBytes, totalBytes } = e.content || {};
      tapeLoadPhase = "download";
      tapeLoadProgress = progress !== null ? progress * 0.5 : 0; // Download is 0-50%
      
      if (totalBytes && receivedBytes) {
        const mb = (receivedBytes / 1024 / 1024).toFixed(2);
        const totalMb = (totalBytes / 1024 / 1024).toFixed(2);
        tapeLoadMessage = `DOWNLOADING ${mb}/${totalMb} MB`;
      } else {
        tapeLoadMessage = "DOWNLOADING ZIP";
      }
      
      requestPaint();
    }
    return true;
  }
  
  if (e.is("tape:load-progress")) {
    if (isLoadingTape) {
      const { phase, progress, loadedFrames, totalFrames } = e.content || {};
      
      if (phase === "frames") {
        tapeLoadPhase = "frames";
        tapeLoadProgress = 0.5 + (progress * 0.5); // Frames is 50-100%
        tapeLoadMessage = `LOADING FRAMES ${loadedFrames}/${totalFrames}`;
      }
      
      // Check if loading is complete
      if (progress === 1) {
        const finish = () => {
          isLoadingTape = false;
          tapeLoadPhase = "";
          tapeLoadProgress = 0;
          tapeLoadMessage = "";
          requestPaint();
        };
        if (isSynthTape) finish();
        else setTimeout(finish, 500); // Show completion for a downloaded tape.
      }
      
      requestPaint();
    }
    return true;
  }
  
  return false;
}

// Called when leaving the video disk (e.g., pressing escape to go back to prompt)
function leave({ send, rec, system }) {
  if (system?.merry) {
    delete system.merry.cutSynth;
    delete system.merry.retimeSynth;
  }
  tapeRequest?.abort();
  tapeRequest = null;
  console.log("📼 Leaving video disk - stopping tape playback");
  if (!postedTapeCode) cancelTapeDraft(send);
  // End the presentation properly — otherwise rec.presenting stays true
  // and the bottom progress bar cursor haunts the next piece (prompt).
  if (isSynthTape) send({type: "tape:leave-synth"});
  rec?.unpresent?.();
  jamLeave(); // Tell sibling windows we're gone; stop heartbeating.
  isScrubbing = false;
  inertiaActive = false;
  brakeHolding = false;
  brakeResume = false;
  holdTime = 0;
  elasticAnchorX = null;
  scrollScrubbing = false;
  tapDipTime = -1;
  wheelActive = false;
  sustained = false;
  slowParked = false;
  flickVel = 0;
  scratchVelocity = 0;
  lastScratchEventAt = 0;
  driveDirection = 1;
  scrubSpeed = 0;
  scrubCurrentProgress = 0;
  stickyTargetProgress = null;
  scrubStripBtn = null;
  scrubMoved = false;
  scrubAudioSpeed = 1;
  isMp4Tape = false;
  lastCursorScrub = null;
  timelineGrab = null;
  timeline = null;
  synthAuto = false;
  autoScript = null;
  autoSeg = null;

  // Stop any playing tape audio/video
  send({ type: "tape:audio-shift", content: 0 });
  send({ type: "tape:stop" });
}

export { meta, boot, paint, sim, act, signal, receive, leave };

// 📚 Library (Useful functions used throughout the piece)

// 🎛️ Make sure the scrub drive owns playback (used by deck keys) — engages
// a sustained 1× drive if nothing else is driving.
function ensureDriven(rec, send) {
  if (
    isScrubbing ||
    sustained ||
    wheelActive ||
    brakeResume ||
    inertiaActive ||
    tapDipTime >= 0
  ) {
    return;
  }
  scrubCurrentProgress = rec.presentProgress || 0;
  scrubSpeed = 1;
  driveDirection = 1;
  sustained = true;
  if (!rec.playing) rec.play();
  send({
    type: "recorder:present:seek",
    content: { progress: scrubCurrentProgress, speedScrub: true, scrubbing: true },
  });
}

// 🧪 Synthtape autopilot — a scripted stand-in for the finger. Each segment
// either lets the tape roll, holds a scrub speed, or releases into inertia,
// then the observed progress delta is graded against the physics. All output
// is console-greppable by 🧪 so a headless run can assert on it.
function autopilotProgress(rec) {
  return isScrubbing || inertiaActive
    ? scrubCurrentProgress
    : (rec.presentProgress ?? scrubCurrentProgress);
}

function autopilot(rec, send, simDt) {
  if (!autoScript) {
    autoScript = [
      { name: "roll", mode: "play", frames: 90 },
      { name: "fast forward", mode: "scrub", speed: 3, frames: 90 },
      { name: "release into inertia", mode: "coast" },
      { name: "reverse", mode: "scrub", speed: -2, frames: 90 },
      { name: "release from reverse", mode: "coast" },
      { name: "slow crawl", mode: "scrub", speed: 0.5, frames: 60 },
      { name: "final release", mode: "coast" },
      { name: "tap dip", mode: "dip" },
      { name: "scratch", mode: "scratch", frames: 150 },
      { name: "scratch release", mode: "coast" },
      { name: "fast scratch", mode: "scratch", frames: 120, hz: 4, amp: 2.2 },
      { name: "fast scratch release", mode: "coast" },
      { name: "touch brake", mode: "brake", frames: 90 },
      { name: "brake release spin-up", mode: "brakeRelease" },
    ];
    console.log(`🧪 SYNTHSCRUB autopilot engaged: ${autoScript.length} segments`);
  }

  if (!autoSeg) {
    autoSeg = autoScript.shift();
    if (!autoSeg) {
      const failed = autoChecks.filter((c) => !c.pass);
      console.log(
        `🧪 SYNTHSCRUB REPORT: ${autoChecks.length - failed.length}/${autoChecks.length} checks passed`,
      );
      autoChecks.forEach((c) =>
        console.log(`🧪 ${c.pass ? "PASS" : "FAIL"} — ${c.name}: ${c.detail}`),
      );
      synthAuto = false;
      return;
    }
    autoTimer = 0;
    autoSegStartProgress = autopilotProgress(rec);
    autoSegStartTime = performance.now();
    autoDtSum = 0;
    autoPhysTicks = 0;
    autoSpeedMin = Infinity;
    autoSpeedMax = -Infinity;
    autoPrevPos = null;
    autoAnomalies = 0;
    autoMotionSum = 0;
    if (autoSeg.mode === "scrub" || autoSeg.mode === "scratch") {
      if (!isScrubbing) {
        inertiaActive = false;
        sustained = false;
        slowParked = false;
        wheelActive = false;
        // Position must be captured BEFORE isScrubbing flips — after the
        // flip autopilotProgress() returns the stale scrub position.
        scrubCurrentProgress = autoSegStartProgress;
        isScrubbing = true;
        if (!rec.playing) rec.play();
        send({
          type: "recorder:present:seek",
          content: { progress: scrubCurrentProgress, speedScrub: true, scrubbing: true },
        });
      }
      scrubSpeed = autoSeg.mode === "scrub" ? autoSeg.speed : 0;
    } else if (autoSeg.mode === "coast") {
      isScrubbing = false;
      if (Math.abs(scrubSpeed) > 0.1) {
        inertiaActive = true;
      } else {
        // Nothing to coast — end the scrub cleanly.
        scrubSpeed = 0;
        inertiaActive = false;
        nudgeTapeAudioSpeed(send, 1);
        send({
          type: "recorder:present:seek",
          content: { progress: scrubCurrentProgress, scrubEnd: true },
        });
      }
    } else if (autoSeg.mode === "brake") {
      // Same engage the held finger triggers in sim. Position captured
      // before the isScrubbing flip, as above.
      inertiaActive = false;
      brakeResume = false;
      sustained = false;
      slowParked = false;
      wheelActive = false;
      resumeTarget = 1;
      scrubCurrentProgress = autoSegStartProgress;
      isScrubbing = true;
      brakeHolding = true;
      scrubMoved = true;
      scrubSpeed = 1;
      if (!rec.playing) rec.play();
      send({
        type: "recorder:present:seek",
        content: { progress: scrubCurrentProgress, speedScrub: true, scrubbing: true },
      });
    } else if (autoSeg.mode === "brakeRelease") {
      isScrubbing = false;
      brakeHolding = false;
      brakeResume = true;
    } else if (autoSeg.mode === "dip") {
      // Same state a single tap triggers.
      inertiaActive = false;
      brakeResume = false;
      sustained = false;
      slowParked = false;
      wheelActive = false;
      isScrubbing = false;
      dipBase = 1;
      scrubCurrentProgress = autoSegStartProgress;
      scrubSpeed = 1;
      tapDipTime = 0;
      if (!rec.playing) rec.play();
      send({
        type: "recorder:present:seek",
        content: { progress: scrubCurrentProgress, speedScrub: true, scrubbing: true },
      });
    }
    console.log(
      `🧪 SYNTHSCRUB segment "${autoSeg.name}" from ${(autoSegStartProgress * 100).toFixed(1)}%`,
    );
    return;
  }

  autoTimer += 1;
  if (autoSeg.mode === "scratch") {
    // 🎚️ Musical scratch: the rate rocks like a hand on the reel —
    // amplitude and tempo per segment (default ±3.2× at 2Hz).
    const amp = autoSeg.amp || 3.2;
    const hz = autoSeg.hz || 2;
    scrubSpeed = amp * Math.sin((autoTimer / 120) * Math.PI * 2 * hz);
  }
  if (autoSeg.mode === "scrub") {
    scrubSpeed = autoSeg.speed; // Hold the drag
    // Trace per-tick steps: a step against the commanded direction (or far
    // short of it) means something outside the physics rewrote the position.
    if (autoPrevPos !== null && autoAnomalies < 12) {
      const step = scrubCurrentProgress - autoPrevPos;
      const expectedStep =
        (autoSeg.speed * simDt) / (tapeInfo?.totalDuration || 10);
      if (
        Math.sign(step) !== Math.sign(expectedStep) ||
        Math.abs(step) < Math.abs(expectedStep) * 0.5
      ) {
        autoAnomalies += 1;
        console.log(
          `🧪 STEP ANOMALY tick ${autoTimer}: pos ${(scrubCurrentProgress * 100).toFixed(2)}% step ${(step * 100).toFixed(3)}% expected ${(expectedStep * 100).toFixed(3)}% presentProgress ${((rec.presentProgress ?? 0) * 100).toFixed(2)}%`,
        );
      }
    }
    autoPrevPos = scrubCurrentProgress;
  }

  const done =
    autoSeg.mode === "coast"
      ? (!inertiaActive && !isScrubbing && !brakeResume) || autoTimer > 600
      : autoSeg.mode === "brakeRelease"
        ? !brakeResume || autoTimer > 600
        : autoSeg.mode === "dip"
          ? tapDipTime < 0 || autoTimer > 600
          : autoTimer >= autoSeg.frames;
  if (!done) return;

  const progress = autopilotProgress(rec);
  let delta = progress - autoSegStartProgress;
  // The tape wraps at the seam now — unwrap the delta.
  if (delta > 0.5) delta -= 1;
  else if (delta < -0.5) delta += 1;
  const wallSeconds = (performance.now() - autoSegStartTime) / 1000;
  let pass = true;
  let detail = `Δ ${(delta * 100).toFixed(1)}% over ${wallSeconds.toFixed(2)}s [phys ${autoPhysTicks} ticks, ${autoDtSum.toFixed(2)}s, speed ${autoSpeedMin === Infinity ? "-" : autoSpeedMin.toFixed(2)}..${autoSpeedMax === -Infinity ? "-" : autoSpeedMax.toFixed(2)}, dur ${tapeInfo?.totalDuration ?? "null"}]`;
  if (autoSeg.mode === "play") {
    pass = delta > 0;
    detail += pass ? " (advanced under normal play)" : " (tape did not advance)";
  } else if (autoSeg.mode === "scrub") {
    const totalDuration = tapeInfo?.totalDuration || 10; // Same fallback as the physics
    // Effective speed from the true motion integral — Δposition can't
    // count multiple wraps around a short tape, the integral can.
    const effective =
      (autoMotionSum * totalDuration) / Math.max(wallSeconds, 0.001);
    pass =
      Math.sign(autoMotionSum) === Math.sign(autoSeg.speed) &&
      Math.abs(effective / autoSeg.speed - 1) < 0.25;
    detail += ` effective ${effective.toFixed(2)}× vs commanded ${autoSeg.speed}×`;
  } else if (autoSeg.mode === "coast") {
    pass = !inertiaActive && !isScrubbing && scrubSpeed === 0;
    if (!pass) {
      detail += ` (stuck: speed=${scrubSpeed.toFixed(2)})`;
      // Force a clean state so later segments still run.
      inertiaActive = false;
      scrubSpeed = 0;
      nudgeTapeAudioSpeed(send, 1);
    } else {
      detail += " (inertia converged)";
    }
  } else if (autoSeg.mode === "scratch") {
    const totalDuration = tapeInfo?.totalDuration || 10;
    const amp = autoSeg.amp || 3.2;
    const driftSecs = Math.abs(autoMotionSum * totalDuration);
    pass =
      autoSpeedMax > amp * 0.45 && autoSpeedMin < -amp * 0.45 && driftSecs < 0.7;
    detail += ` (rate swung ${autoSpeedMin.toFixed(1)}..${autoSpeedMax.toFixed(1)}×, net drift ${driftSecs.toFixed(2)}s)`;
  } else if (autoSeg.mode === "dip") {
    const totalDuration = tapeInfo?.totalDuration || 10;
    pass =
      tapDipTime < 0 &&
      autoSpeedMin < 0.3 &&
      autoSpeedMax <= 1.05 &&
      Math.abs(autoMotionSum * totalDuration) < 0.3;
    detail += ` (dipped to ${autoSpeedMin === Infinity ? "?" : autoSpeedMin.toFixed(2)}× and back)`;
  } else if (autoSeg.mode === "brake") {
    pass = scrubSpeed < 0.05;
    detail += ` (speed sagged to ${scrubSpeed.toFixed(3)}×)`;
    // Hold ends here; the next segment releases.
  } else if (autoSeg.mode === "brakeRelease") {
    pass = !brakeResume;
    if (!pass) {
      detail += " (spin-up never converged)";
      brakeResume = false;
      scrubSpeed = 0;
      nudgeTapeAudioSpeed(send, 1);
    } else {
      detail += " (spun back up to 1×)";
    }
  }
  autoChecks.push({ name: autoSeg.name, pass, detail });
  console.log(`🧪 SYNTHSCRUB ${pass ? "PASS" : "FAIL"} — ${autoSeg.name}: ${detail}`);
  autoSeg = null;
}
