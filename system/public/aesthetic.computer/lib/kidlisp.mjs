// Kidlisp, 24.4.17.12.03
// A lisp interpreter / compiler for writing Aesthetic Computer pieces.
// FORCE RELOAD: 2026-01-28-FETCH-KIDLISP-METADATA

// ❤️‍🔥 TODO: Add UTC Support to s... timers. etc. to be compatible with 'clock.mjs'.
//        - Selectabe values via game controller.

import {
  parseMelody,
  parseSequentialMelody,
  buildMelodyState,
  buildSequenceState,
  sequenceDurationBeats,
  noteToTone,
  applyPCenterShifts,
} from "./melody-parser.mjs";
import { buildColoredMelodyString } from "./melody-highlighter.mjs";
import { emojiMetrics, hasEmoji, prepareEmoji } from "../disks/common/laklok-emoji.mjs";
import { stripColorCodes } from "./color-codes.mjs";
import { RichTextFlow, richNode, richLink } from "./rich-text.mjs";
import { KidLispExecution } from "./kidlisp-execution.mjs";

// Global second-based tempo: ms per parser duration-unit. A plain note (parser
// duration 2.0) = 1000ms = 1s; `.` subdivides (0.5s…), `,` multiplies (2s…).
// Melody scheduling + Ns timers all derive from the synced AC clock, so a beat,
// a second, and a plain note are the same thing and stay musically locked.
const MELODY_BASE_MS = 500;
// How far ahead clock onsets are sent: a frame or two, plus the lead a sung
// glyph's consonant takes before its vowel lands on the beat.
const MELODY_LOOKAHEAD_MS = 350;
import { qrcode as qr } from "../dep/@akamfoad/qr/qr.mjs";
import { cssColors, rainbow, zebra, resetZebraCache, resetRainbowCache, staticColorMap } from "./num.mjs";
import { setFadeAlpha, clearFadeAlpha } from "./fade-state.mjs";
// The pad voices — Karplus-Strong pluck, layered bell, waveguide flute, warm sub,
// filtered-noise hat. They live in pads.mjs because that's where they were grown;
// we borrow them rather than growing a second set here, because two definitions of
// "what a bell sounds like" is one too many and they WILL drift.
import { voices } from "./pads.mjs";

// A note: letter, optional sharp/flat, octave. `c4` `f#3` `bb5` `a1`.
const NOTE_LITERAL = /^[a-gA-G](#|s|b|f)?[0-8]$/;

// A voice's first argument is a NOTE, taken raw. It has to be raw, because `c4` is
// also a color in this language and would otherwise arrive as [0,255,0].
const note = (raw, fallback) => {
  if (raw === undefined || raw === null) return fallback;
  const s = unquoteString(String(raw)).trim();
  return s || fallback;
};
import { checkPackMode, getPackMode } from "./pack-mode.mjs";
import { log } from "./logs.mjs";
import { captureFrame, formatTimestamp, generateFilename } from "./frame-capture.mjs";
import { compileProgram, runKernelOverPool, runKernelOnGPU, kernelBackend } from "./kidlisp-compile.mjs";
import { buildMesh, sceneCamera, placeMesh, projectMesh, normalize } from "./kidlisp-mesh.mjs";
import { compileKernel } from "./kidlisp-kernel.mjs";
import { GpuFrame } from "./gpu-frame.mjs";
import {
  getSourceHash,
  getCachedCode,
  setCachedCode,
  tokenize,
  isValidRGBComponent,
  isValidRGBString,
  isKidlispSource,
  encodeKidlispForUrl,
  decodeKidlispFromUrl,
} from "./kidlisp-url.mjs";
import {
  postToParent,
  postKidlispConsoleImage,
  enableKidlispConsole,
  isKidlispConsoleEnabled,
} from "./kidlisp-console.mjs";

// LLM API Specification and examples moved to kidlisp-reference.mjs

// ==================== CHAOS MODE DETECTION ====================
// Chaos mode provides visual output for invalid/random input instead of error spam.
// This makes the system more welcoming - any input produces something interesting.

import { loadPaintingAsAudio } from "./pixel-sample.mjs";
import { voiceMoods, glyphName, soundClockGlyph } from "./voice-moods.mjs";

// Known KidLisp function names (canonical list for chaos detection)
const KIDLISP_FUNCTIONS = new Set([
  // Core drawing
  "wipe", "ink", "line", "box", "flood", "circle", "write", "paste", "stamp", "point", "poly", "embed", "tape",
  "tri", "plot", "shape", "mark", "lines", "rect", "ellipse", "arc", "curve", "bezier",
  // Arithmetic
  "abs", "sqrt", "tan", "exp", "sign", "pow", "atan2", "hypot", "clamp",
  // Pools, hums, console input (kidlisp/PIECE-IL.md)
  "pool", "spawn", "each", "kill", "alive", "empty", "rank", "kernel", "run", "gpu", "set", "uniform", "hum", "tune", "hush", "key", "pad", "else",
  // The 3D layer (kidlisp-mesh.mjs): geometry once, a camera and placements per frame
  "mesh", "camera", "place", "light",
  // Output
  "print", "debug", "log", "console",
  // Math
  "random", "sin", "cos", "tan", "floor", "ceil", "round", "abs", "sqrt", "min", "max", "pow",
  "noise", "lerp", "map", "constrain", "dist",
  // Logic
  "choose", "?", "...", "..", "if", "cond", "and", "or", "not", "no", "yes",
  // Audio
  "overtone", "mic", "amplitude", "melody", "tempo", "speaker", "speak", "sing", "tone", "beep", "sound",
  // Display
  "resolution", "scroll", "flip", "spin", "resetSpin", "smoothspin", "zoom", "blur", "contrast", "pan", "unpan",
  "mask", "unmask", "steal", "putback", "fill", "outline", "stroke", "nofill", "nostroke",
  // Animation
  "wiggle", "sort", "fade", "jump", "bake", "frame", "fps", "auto-density", "scale",
  // Variables
  "def", "set", "let", "var", "const",
  // Control
  "tap", "draw", "now", "die", "later", "repeat", "loop", "range", "each", "for", "while",
  // Data
  "label", "len", "list", "get", "first", "rest", "push", "pop", "slice", "concat", "reverse",
  "flow", "heading", "paragraph", "link", "fetch", "listen",
  // Misc
  "mul", "add", "sub", "div", "mod", "width", "height", "time", "elapsed", "delta",
  // Special
  "rainbow", "zebra", "gradient"
]);

// All color names valid in KidLisp: CSS colors + index shortnames (c0-c150) + patterns
const KIDLISP_COLORS = new Set([
  ...Object.keys(cssColors),
  ...Array.from({ length: 151 }, (_, i) => `c${i}`),
  "rainbow", "zebra", "gradient",
]);

// All known KidLisp words (for recognition testing)
const KIDLISP_VOCABULARY = new Set([...KIDLISP_FUNCTIONS, ...KIDLISP_COLORS]);

// ==================== KIDLISP DOCUMENTATION ====================
// Exportable documentation for all KidLisp functions, intended for:
// - Monaco editor hover/context menu in kidlisp.com
// - LLM assistance and code generation
// - Developer reference
//
// Structure: { name: { signature, description, category, examples?, params?, returns? } }


/**
 * Detect if source code is "chaotic" - meaning it's unlikely to parse correctly
 * as valid KidLisp and should instead produce artistic visual output.
 * 
 * Detection criteria:
 * 1. Low recognition ratio (< 30% known words)
 * 2. High special character ratio (> 50% non-alphanumeric)
 * 3. Severely unbalanced parentheses (ratio > 3:1 or < 1:3)
 * 4. Very short inputs that aren't valid (< 3 chars)
 * 
 * @param {string} source - The source code to analyze
 * @returns {{ isChaotic: boolean, confidence: number, reason: string }} Detection result
 */
function isChaoticSource(source) {
  if (!source || typeof source !== 'string') {
    return { isChaotic: true, confidence: 1.0, reason: 'empty or invalid input' };
  }
  
  const trimmed = source.trim();
  
  // Very short input - could be a typo or single character
  if (trimmed.length < 3) {
    // Single color names or tiny valid code are OK
    if (KIDLISP_VOCABULARY.has(trimmed.toLowerCase())) {
      return { isChaotic: false, confidence: 0.0, reason: 'known word' };
    }
    // Single number is valid
    if (/^\d+$/.test(trimmed)) {
      return { isChaotic: false, confidence: 0.0, reason: 'valid number' };
    }
    return { isChaotic: true, confidence: 0.8, reason: 'too short to be valid' };
  }
  
  // Check parenthesis balance
  const openParens = (source.match(/\(/g) || []).length;
  const closeParens = (source.match(/\)/g) || []).length;
  const parenDiff = Math.abs(openParens - closeParens);
  const maxParens = Math.max(openParens, closeParens, 1);
  const parenBalance = parenDiff / maxParens;
  
  // Severe imbalance suggests random typing
  if (parenBalance > 0.7 && maxParens > 3) {
    return { isChaotic: true, confidence: 0.85, reason: `severely unbalanced parentheses (${openParens} open, ${closeParens} close)` };
  }
  
  // Extract words (alphanumeric sequences)
  const words = source.toLowerCase().match(/[a-z_][a-z0-9_]*/gi) || [];
  
  // Count recognized vs total words
  const recognizedWords = words.filter(w => KIDLISP_VOCABULARY.has(w.toLowerCase()));
  const recognitionRatio = words.length > 0 ? recognizedWords.length / words.length : 0;
  
  // Count special characters vs total length
  const alphanumeric = source.replace(/[^a-zA-Z0-9\s]/g, '');
  const specialRatio = 1 - (alphanumeric.length / source.length);
  
  // Calculate chaos confidence
  let chaosScore = 0;
  let reasons = [];
  
  // Low word recognition
  if (recognitionRatio < 0.2 && words.length >= 3) {
    chaosScore += 0.4;
    reasons.push(`low word recognition (${Math.round(recognitionRatio * 100)}%)`);
  } else if (recognitionRatio < 0.35 && words.length >= 2) {
    chaosScore += 0.25;
    reasons.push(`moderate word recognition (${Math.round(recognitionRatio * 100)}%)`);
  }
  
  // High special character content
  if (specialRatio > 0.6) {
    chaosScore += 0.35;
    reasons.push(`high special char ratio (${Math.round(specialRatio * 100)}%)`);
  } else if (specialRatio > 0.45) {
    chaosScore += 0.2;
    reasons.push(`moderate special char ratio (${Math.round(specialRatio * 100)}%)`);
  }
  
  // Parenthesis issues (mild)
  if (parenBalance > 0.4 && maxParens > 2) {
    chaosScore += 0.2;
    reasons.push(`unbalanced parens (${openParens}/${closeParens})`);
  }
  
  // No valid words at all in a longer input
  if (words.length === 0 && trimmed.length > 10) {
    chaosScore += 0.5;
    reasons.push('no recognizable words');
  }
  
  // Short input with no parentheses that's not a valid color/function name
  // e.g., just "kidlisp" or "hello" or "test" - should trigger chaos mode
  // BUT: Skip this check if source contains commas or newlines (valid KidLisp multi-expression syntax)
  if (openParens === 0 && closeParens === 0 && trimmed.length > 0 && !source.includes(',') && !source.includes('\n')) {
    // Check if the entire input is a single recognized word, color shorthand, or special syntax
    const isValidShorthand = KIDLISP_VOCABULARY.has(trimmed.toLowerCase()) ||
      trimmed.startsWith("fade:") ||
      /^c\d+$/.test(trimmed) ||
      /^p\d+$/.test(trimmed) ||
      isValidRGBString(trimmed.replace(/_/g, " "));
    if (!isValidShorthand) {
      // Not a valid single-word shorthand, and no parentheses = invalid KidLisp
      chaosScore += 0.6;
      reasons.push('no parentheses and not a valid color/function name');
    }
  }

  // No parentheses at all in longer input (valid KidLisp usually has parens)
  // BUT: Skip this check if source contains commas or newlines (valid KidLisp multi-expression syntax)
  if (openParens === 0 && closeParens === 0 && trimmed.length > 20 && !source.includes(',') && !source.includes('\n')) {
    // Check if it's just a color name or simple expression
    const isValidLongShorthand = KIDLISP_VOCABULARY.has(trimmed.toLowerCase()) ||
      trimmed.startsWith("fade:") ||
      /^c\d+$/.test(trimmed) ||
      /^p\d+$/.test(trimmed) ||
      isValidRGBString(trimmed.replace(/_/g, " "));
    if (!isValidLongShorthand) {
      chaosScore += 0.3;
      reasons.push('no parentheses in long input');
    }
  }
  
  const isChaotic = chaosScore >= 0.5;
  
  return {
    isChaotic,
    confidence: Math.min(chaosScore, 1.0),
    reason: reasons.length > 0 ? reasons.join(', ') : 'appears valid',
    stats: {
      words: words.length,
      recognized: recognizedWords.length,
      recognitionRatio,
      specialRatio,
      openParens,
      closeParens,
      parenBalance
    }
  };
}

// Export for testing
export { isChaoticSource, KIDLISP_VOCABULARY, KIDLISP_FUNCTIONS, KIDLISP_COLORS };

// ==================== END CHAOS MODE DETECTION ====================


// Global backdrop state for first-line color shorthand
const globalBackdropState = new Set();

let __kidlispTraceEnabled = false;
let __kidlispExecutionTrace = [];
let __kidlispTraceDepth = 0;
const __KIDLISP_MAX_TRACE_ENTRIES = 200;

function postKidlispConsole(level, message, meta) {
  if (!isKidlispConsoleEnabled()) return;
  const payload = { type: "kidlisp-console", level, message };
  if (meta && typeof meta === "object") {
    if (meta.loc) payload.loc = meta.loc;
    if (meta.kind) payload.kind = meta.kind;
    if (meta.embeddedSource) {
      payload.embeddedSource = meta.embeddedSource;
      // Include the actual source code for tooltip display
      const source = globalCodeCache.get(meta.embeddedSource);
      if (source) {
        payload.embeddedSourceCode = source;
      }
    }
  }
  postToParent(payload);
}

// --- Execution Trace System (for kidlisp.com visualization) ---
// Records the execution path through the KidLisp interpreter

function enableKidlispTrace() {
  __kidlispTraceEnabled = true;
  __kidlispExecutionTrace = [];
  __kidlispTraceDepth = 0;
  if (typeof window !== "undefined") {
    window.__acKidlispTraceEnabled = true;
  }
}

function disableKidlispTrace() {
  __kidlispTraceEnabled = false;
  if (typeof window !== "undefined") {
    window.__acKidlispTraceEnabled = false;
  }
}

function isKidlispTraceEnabled() {
  if (__kidlispTraceEnabled) return true;
  try {
    if (typeof window !== "undefined") return window.__acKidlispTraceEnabled === true;
    return false;
  } catch {
    return false;
  }
}

function clearExecutionTrace() {
  __kidlispExecutionTrace = [];
  __kidlispTraceDepth = 0;
}

function recordTraceEntry(type, expr, result, source, startPos, endPos) {
  if (!isKidlispTraceEnabled()) return;
  if (__kidlispExecutionTrace.length >= __KIDLISP_MAX_TRACE_ENTRIES) return;
  
  // Build trace entry
  const entry = {
    id: __kidlispExecutionTrace.length,
    type, // 'enter', 'exit', 'call', 'primitive', 'value'
    depth: __kidlispTraceDepth,
    timestamp: performance.now(),
    expr: formatExprForTrace(expr),
    exprType: getExprType(expr),
  };
  
  if (result !== undefined) entry.result = formatExprForTrace(result);
  if (source) entry.source = source.substring(0, 100);
  if (startPos !== undefined) entry.startPos = startPos;
  if (endPos !== undefined) entry.endPos = endPos;
  
  __kidlispExecutionTrace.push(entry);
}

function traceEnter(expr, source, startPos, endPos) {
  recordTraceEntry('enter', expr, undefined, source, startPos, endPos);
  __kidlispTraceDepth++;
}

function traceExit(expr, result) {
  __kidlispTraceDepth = Math.max(0, __kidlispTraceDepth - 1);
  recordTraceEntry('exit', expr, result);
}

function getExecutionTrace() {
  return __kidlispExecutionTrace.slice(); // Return a copy
}

function postExecutionTrace() {
  if (!isKidlispTraceEnabled()) {
    return;
  }
  const trace = getExecutionTrace();
  if (trace.length === 0) {
    return;
  }
  
  postToParent({
    type: 'kidlisp-trace',
    trace,
    timestamp: performance.now()
  });
}

function formatExprForTrace(expr) {
  if (expr === null || expr === undefined) return String(expr);
  if (typeof expr === 'number' || typeof expr === 'string' || typeof expr === 'boolean') {
    return expr;
  }
  if (Array.isArray(expr)) {
    if (expr.length === 0) return '()';
    const head = expr[0];
    if (expr.length <= 3) {
      return `(${expr.map(formatExprForTrace).join(' ')})`;
    }
    return `(${head} ...)`;
  }
  if (typeof expr === 'function') return '<fn>';
  if (typeof expr === 'object') return '{...}';
  return String(expr);
}

function getExprType(expr) {
  if (expr === null) return 'null';
  if (expr === undefined) return 'undefined';
  if (typeof expr === 'number') return 'number';
  if (typeof expr === 'string') return 'string';
  if (typeof expr === 'boolean') return 'boolean';
  if (Array.isArray(expr)) {
    if (expr.length === 0) return 'empty-list';
    const head = expr[0];
    if (typeof head === 'string') {
      // Check for known function types
      const specials = ['def', 'if', 'later', 'repeat', 'once', 'tap', 'drag', 'let'];
      if (specials.includes(head)) return 'special-form';
      return 'function-call';
    }
    return 'list';
  }
  if (typeof expr === 'function') return 'function';
  return 'object';
}

function kidlispOffsetToLineCol(source, offset) {
  const clamped = Math.max(0, Math.min(Number(offset) || 0, source.length));
  let line = 1;
  let col = 1;
  for (let i = 0; i < clamped; i++) {
    if (source[i] === "\n") {
      line++;
      col = 1;
    } else {
      col++;
    }
  }
  return { line, col };
}

function formatConsoleArgs(args) {
  return args
    .map((arg) => {
      if (arg instanceof Error) return arg.message || String(arg);
      if (typeof arg === "string") return arg;
      try {
        return JSON.stringify(arg);
      } catch {
        return String(arg);
      }
    })
    .join(" ");
}

function withKidlispConsoleCapture(fn) {
  if (!isKidlispConsoleEnabled() || typeof console === "undefined") return fn();

  const shouldForward = (args) => {
    if (!args || args.length === 0) return false;
    const first = args[0];
    if (typeof first !== "string") return false;
    return (
      first.startsWith("❌ KidLisp") ||
      first.startsWith("⚠️ KidLisp") ||
      first.startsWith("❗ Invalid `") ||
      first.startsWith("⛔ Evaluation failure") ||
      first.startsWith("📝 LOG:") ||
      first.startsWith("🔧 DEBUG:")
    );
  };

  const original = {
    log: console.log,
    info: console.info,
    warn: console.warn,
    error: console.error,
  };

  const wrap = (level, originalFn) =>
    (...args) => {
      try {
        if (shouldForward(args)) {
          postKidlispConsole(level, formatConsoleArgs(args));
        }
      } catch {
        // ignore
      }
      return originalFn.apply(console, args);
    };

  try {
    console.log = wrap("log", original.log);
    console.info = wrap("info", original.info);
    console.warn = wrap("warn", original.warn);
    console.error = wrap("error", original.error);
    return fn();
  } finally {
    console.log = original.log;
    console.info = original.info;
    console.warn = original.warn;
    console.error = original.error;
  }
}


// Global map to track which sources are currently being cached
// This prevents multiple simultaneous cache attempts for the same source
const cachingInProgressMap = new Map();

// Function to check if a source is currently being cached
function isCachingInProgress(source) {
  const hash = getSourceHash(source);
  return cachingInProgressMap.get(hash) || false;
}

// Function to mark a source as being cached
function setCachingInProgress(source, inProgress) {
  const hash = getSourceHash(source);
  if (inProgress) {
    cachingInProgressMap.set(hash, true);
  } else {
    cachingInProgressMap.delete(hash);
  }
}


/* #region 🏁 TODO 
 - [🟢] Write the graphics and interaction module for the step debugger.
 - [] Resaving the kidlisp file should not reload the whole frontend stack.
 - [] Evaluate `hoot` lang / give it a try? https://spritely.institute/hoot
  *** kidlisp debugger ***
    - [] light up each line as it executes
    - [] be able to see the values visually connect
    - [] the debugger would eventually become the editor...
    - [] and it needs to be built into the running page
    - [] this starts by making a drawing / graph of the ast
    - [] and by lighting up each list / atom as it gets evaluated / lighting
 - [] `def` and `later` should be the same keyword.
 - [] Should code reloads reset the state or could I dump
      the state on each reload?
  - [] Add a "loading..." display until the network request completes.
  - [] Add a button to each handle, similar to the `list` command.
  - [] How should assignment actually work?
  - [] And shorthand for incrementing a value.
  - [] Implement: ; (once (wipe black))
  - [] Is there a way to get live updates
      to be even faster while using the
      lisp?
    - [] Like being able to soft-reset the environment
        parse the code but nothing else.
  - [] Runtime Modes
    - [] Everything should be "alive" in a continuous loop
        and for optimization or one-time effects, elements
        can be striken from the AST like global definitions.
  - [] Could all `defs` be removed from the parsed AST once they run once?
  - [] Add a repeat like goto statement?
  - [] Or something to enable looping.
  - [] Add the ability to make sound.
  + Done
  - [x] Closing and opening the VS Code extension should remember the last piece
      loaded.
   - [x] This should work by broadcasting the piece slug to the extension
        on each switch then using that for the page open url, but not storing
        it across vscode opened and closed
        sessions.
  - [x] Refactored for multiple environment support - 2025.6.17
  - [x] Have tests run automatically in some window.
  - [x] Set up this module with some actual JavaScript testing framework
       with expectations so I can make sure it passes.
  - [x] Add named function definitions.
  + [x] Add variable setting and retrieval.
  - [x] Get publishing working for lisp code / pasted code.
  - [x] Add global variables / more complex programming.
  - [x] Add support for comments.
  - [x] Get a named command running through, like "line" and "ink". 
#endregion */

const VERBOSE = false;
const PERF_LOG = false; // Enable performance logging
const { floor, max } = Math;

// 🗄️ Global $code caching system (shared across all KidLisp instances)
// This provides multi-level caching: RAM → IndexedDB → Network → TEIA
const globalCodeCache = new Map(); // In-memory cache for current session
let persistentStoreRef = null; // Reference to the persistent store system

// Initialize persistent cache when store becomes available
function initPersistentCache(store) {
  if (!persistentStoreRef && store) {
    persistentStoreRef = store;
    // console.log("%c🗄️ $cache ready", 'color: #4CAF50; font-weight: bold;');
  }
  
  // Prefill globalCodeCache from bundle if available
  const globalScope = (function () {
    if (typeof window !== 'undefined') return window;
    if (typeof globalThis !== 'undefined') return globalThis;
    if (typeof global !== 'undefined') return global;
    if (typeof self !== 'undefined') return self;
    return {};
  })();
  
  if (globalScope.acPREFILL_CODE_CACHE && !globalCodeCache.size) {
    const prefillData = globalScope.acPREFILL_CODE_CACHE;
    for (const [cacheId, source] of Object.entries(prefillData)) {
      globalCodeCache.set(cacheId, source);
    }
    // Silently prefill cache in PACK mode
  }
}

// Get from persistent cache (IndexedDB)
async function getFromPersistentCache(cacheId) {
  if (!persistentStoreRef) return null;

  try {
    const data = await persistentStoreRef.retrieve(`kidlisp-code:${cacheId}`, "local:db");
    if (data && data.source) {
      return data.source;
    }
  } catch (error) {
    console.warn(`Failed to retrieve from persistent cache: ${cacheId}`, error);
  }
  return null;
}

// Save to persistent cache (IndexedDB)
async function saveToPersistentCache(cacheId, source) {
  if (!persistentStoreRef) return;

  try {
    persistentStoreRef[`kidlisp-code:${cacheId}`] = {
      source,
      cached: Date.now(),
      version: 1
    };
    persistentStoreRef.persist(`kidlisp-code:${cacheId}`, "local:db");
    // console.log(`%c� ${cacheId}`, 'color: #FF9800; font-weight: bold;');
  } catch (error) {
    console.warn(`Failed to save to persistent cache: ${cacheId}`, error);
  }
}

// Multi-level cache retrieval: RAM → IndexedDB → Network → TEIA
async function getCachedCodeMultiLevel(cacheId) {
  // Level 1: Check RAM cache (fastest)
  if (globalCodeCache.has(cacheId)) {
    return globalCodeCache.get(cacheId);
  }

  // Level 1.5: Check OBJKT pre-cached codes (for offline packages)
  const globalScope = (function () {
    if (typeof window !== 'undefined') return window;
    if (typeof globalThis !== 'undefined') return globalThis;
    if (typeof global !== 'undefined') return global;
    if (typeof self !== 'undefined') return self;
    return {};
  })();

  if (globalScope.objktKidlispCodes && globalScope.objktKidlispCodes[cacheId]) {
    const teiaSource = globalScope.objktKidlispCodes[cacheId];
    // Cache in RAM for future access
    globalCodeCache.set(cacheId, teiaSource);
    return teiaSource;
  }

  // Level 2: Check IndexedDB (fast)
  const persistentSource = await getFromPersistentCache(cacheId);
  if (persistentSource) {
    // Cache in RAM for future access
    globalCodeCache.set(cacheId, persistentSource);
    return persistentSource;
  }

  // Level 3: Network fetch (slowest)
  const networkSource = await fetchCachedCode(cacheId);
  if (networkSource) {
    // Cache at all levels
    globalCodeCache.set(cacheId, networkSource);
    await saveToPersistentCache(cacheId, networkSource);
    return networkSource;
  }

  return null;
}

// Clear all caches (useful for development/debugging)
function clearAllCaches() {
  globalCodeCache.clear();
  // console.log("%c🗑️ $cache cleared", 'color: #FF5722; font-weight: bold;');
}

// Save a code to all cache levels (when user creates/saves a piece)
function saveCodeToAllCaches(cacheId, source) {
  globalCodeCache.set(cacheId, source);
  saveToPersistentCache(cacheId, source);
}

// Performance tracking utilities
const perfTimers = {};
const perfLogs = []; // Store logs for display in piece
const perfOrder = [
  "parse",
  "precompile",
  "frame-evaluation",
  "repeat-setup",
  "repeat-with-iterator",
  "fast-draw-loop",
]; // Fixed order for consistent display

function perfStart(label) {
  if (PERF_LOG) perfTimers[label] = performance.now();
}
function perfEnd(label) {
  if (PERF_LOG && perfTimers[label]) {
    const duration = performance.now() - perfTimers[label];
    if (duration > 0.1) {
      // Only log operations > 0.1ms
      const logEntry = `${label}: ${duration.toFixed(2)}ms`;

      // Remove existing entry for this label to maintain order
      const existingIndex = perfLogs.findIndex((log) =>
        log.startsWith(label + ":"),
      );
      if (existingIndex !== -1) {
        perfLogs.splice(existingIndex, 1);
      }

      // Insert in correct position based on perfOrder
      const orderIndex = perfOrder.indexOf(label);
      if (orderIndex !== -1) {
        // Find where to insert based on order
        let insertIndex = 0;
        for (let i = 0; i < perfLogs.length; i++) {
          const logLabel = perfLogs[i].split(":")[0];
          const logOrderIndex = perfOrder.indexOf(logLabel);
          if (logOrderIndex !== -1 && logOrderIndex < orderIndex) {
            insertIndex = i + 1;
          }
        }
        perfLogs.splice(insertIndex, 0, logEntry);
      } else {
        // If not in predefined order, add at end
        perfLogs.push(logEntry);
      }

      // Keep only last 8 logs to avoid memory issues
      if (perfLogs.length > 8) perfLogs.splice(8);
    }
    delete perfTimers[label];
  }
}

// 🎰 Parser & Evaluation utility functions (stateless)
const identifierRegex = /[$a-zA-Z_]\w*/g;
const validIdentifierRegex = /^[$a-zA-Z_]\w*$/;

// Mask string literals and comments with "_" (same length, delimiting quotes
// and the ";" kept) so line-level passes can find separators, comments, and
// parens without cutting through text like "hi, there; (ok)".
function maskStringsAndComments(text) {
  let out = "";
  let i = 0;
  while (i < text.length) {
    const ch = text[i];
    if (ch === ";") {
      const newline = text.indexOf("\n", i);
      const stop = newline === -1 ? text.length : newline;
      out += ";" + "_".repeat(stop - i - 1);
      i = stop;
      continue;
    }
    if (ch === '"' || ch === "'") {
      let j = i + 1;
      while (j < text.length && text[j] !== ch && text[j] !== "\n") {
        j += text[j] === "\\" ? 2 : 1;
      }
      if (j < text.length && text[j] === ch) {
        out += ch + "_".repeat(j - i - 1) + ch;
        i = j + 1;
        continue;
      }
    }
    out += ch;
    i++;
  }
  return out;
}

// Split on a separator character, ignoring any inside strings or comments.
function splitOutsideStrings(text, separator) {
  const masked = maskStringsAndComments(text);
  const parts = [];
  let start = 0;
  for (let i = 0; i < masked.length; i++) {
    if (masked[i] === separator) {
      parts.push(text.slice(start, i));
      start = i + 1;
    }
  }
  parts.push(text.slice(start));
  return parts;
}

// Drop a trailing ";" comment, leaving semicolons inside strings alone.
function stripLineComment(line) {
  const commentIndex = maskStringsAndComments(line).indexOf(";");
  return commentIndex === -1 ? line : line.substring(0, commentIndex);
}

function tokenizeForParser(input) {
  if (VERBOSE) console.log("🪙 Tokenizing (pos):", input);

  const regex = /\s*(;.*|[(),]|"(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*'|[^\s()";',]+)/g;
  const tokens = [];
  let match;
  while ((match = regex.exec(input)) !== null) {
    const token = match[1];
    if (!token.startsWith(";")) {
      const tokenStart = match.index + match[0].indexOf(token);
      tokens.push({ value: token, pos: tokenStart });
    }
  }

  // Keep input length for error reporting
  tokens._inputLength = input.length;

  // Auto-close incomplete expressions by counting parentheses balance
  let parenBalance = 0;
  for (const token of tokens) {
    if (token.value === "(") {
      parenBalance++;
    } else if (token.value === ")") {
      parenBalance--;
    }
  }

  // Add closing parentheses for any unclosed expressions
  while (parenBalance > 0) {
    tokens.push({ value: ")", pos: input.length });
    parenBalance--;
  }

  if (VERBOSE) console.log("🪙 Tokens (pos):", tokens.map((t) => t.value));
  return tokens;
}

function readFromTokens(tokens) {
  const result = [];
  while (tokens.length > 0) {
    if (tokens[0].value === ")") {
      const err = new Error("Unexpected ')'");
      err.kidlispOffset = tokens[0].pos;
      throw err;
    }

    // Skip commas - they're expression separators, not expressions themselves
    if (tokens[0].value === ",") {
      tokens.shift();
      continue;
    }

    // Check if the current token is a timing expression (both simple like "1.5s" and repeating like "2s...")
    const currentToken = tokens[0].value;

    if (/^\d*\.?\d+[s]\.\.\.?$/.test(currentToken) || /^\d*\.?\d+[s]!?$/.test(currentToken)) {
      // This is a timing token, collect it and all following expressions until we hit another timing token or end
      const timingExpr = [readExpression(tokens)]; // Read the timing token itself

      // Collect all following expressions until we hit another timing token or run out
      while (
        tokens.length > 0 &&
        tokens[0].value !== ")" &&
        tokens[0].value !== "," && // Stop at commas too
        !/^\d*\.?\d+[s]\.\.\.?$/.test(tokens[0].value) &&
        !/^\d*\.?\d+[s]!?$/.test(tokens[0].value)
      ) {
        const nextExpr = readExpression(tokens);
        timingExpr.push(nextExpr);
      }

      result.push(timingExpr);
    } else {
      const expr = readExpression(tokens);
      result.push(expr);
    }
  }
  return result;
}

// `red box 3 2 3` — a colour in front of a shape inks it. Only these shapes,
// so a colour followed by anything else keeps meaning what it always did.
const INKABLE = /^([a-z]+|c\d+)\s+(box|circle|line|point|shape|poly|tri|oval|write|flood)\b/;
function inked(statement) {
  const [, color] = INKABLE.exec(statement) || [];
  if (!color || !(cssColors[color] || /^c\d+$/.test(color))) return null;
  return `(ink ${color}) (${statement.slice(color.length).trim()})`;
}

// Arithmetic over lists as well as numbers. A number meets every element
// (`(* red 0.5)` is a darker red) and two lists meet element by element.
// Lists of different lengths have no element-by-element meaning — APL calls
// it a length error — so that is said once and the part both have is used.
const lengthErrors = new Set();
function spread(values, fn) {
  const lengths = [...new Set(values.filter(Array.isArray).map((v) => v.length))];
  const length = Math.min(...lengths);
  if (lengths.length > 1) {
    const msg = `❌ Lists of different lengths (${lengths.join(" and ")}) do not line up; only the first ${length} of each were used.`;
    if (!lengthErrors.has(msg)) {
      lengthErrors.add(msg);
      if (isKidlispConsoleEnabled()) postKidlispConsole("error", msg, { kind: "length-mismatch" });
      console.error(msg);
    }
  }
  return Array.from({ length }, (_, i) => {
    const column = values.map((v) => (Array.isArray(v) ? v[i] : v)).filter((v) => typeof v === "number");
    return column.length ? column.reduce(fn) : 0;
  });
}

// A list of numbers is already a value — a colour, a point — not a call.
const isList = (arg) => Array.isArray(arg) && arg.length > 0 && arg.every((n) => typeof n === "number");

// A colour word in arithmetic stands for its red, green and blue.
function colorOr(arg, value) {
  const named = typeof arg === "string" && typeof value !== "number" && !Array.isArray(value) && cssColors[arg];
  return named ? [...named] : value;
}

function readExpression(tokens) {
  if (tokens.length === 0) {
    const err = new Error("Unexpected end of input");
    err.kidlispOffset = typeof tokens._inputLength === "number" ? tokens._inputLength : 0;
    throw err;
  }
  const tokenObj = tokens.shift();
  const token = tokenObj.value;
  if (token === "(") {
    const list = [];
    while (tokens.length > 0 && tokens[0].value !== ")") {
      list.push(readExpression(tokens));
    }
    if (tokens.length === 0) {
      // Auto-closing should have handled this, but just in case
      console.warn("🔧 Auto-closing: Missing ')' was handled by tokenizer");
      return list;
    }
    tokens.shift(); // Remove the ')'
    return list;
  } else {
    return atom(token);
  }
}

function atom(token) {
  // Check for both double quotes and single quotes
  if ((token[0] === '"' && token[token.length - 1] === '"') ||
      (token[0] === "'" && token[token.length - 1] === "'")) {
    // Keep the delimiting quotes for later processing, but resolve escaped
    // quotes inside so \"yes\" prints as "yes".
    const quote = token[0];
    const body = token.slice(1, -1).replaceAll("\\" + quote, quote);
    return quote + body + quote;
  } else if (/^\d*\.?\d+[s]\.\.\.?$/.test(token)) {
    // Preserve tokens like "1s...", "2s...", "1.5s..." as strings for timed iteration
    return token;
  } else if (/^\d*\.?\d+[s]$/.test(token)) {
    // Preserve tokens like "1s", "2s", "10s", "1.5s", "0.3s" as strings for timing
    return token;
  } else if (/^\d*\.?\d+[wh]$/.test(token)) {
    // `.5w`, `0.3h` — a number against the screen: half the width, a third
    // of the height. (Without this the suffix was dropped and `.5w` was 0.5.)
    return ["*", parseFloat(token), token.at(-1)];
  } else if (isNaN(Number(token)) && (MATH_CHAIN.test(token) || MATH_OPEN.test(token))) {
    // Math led by a number, `0.4*u` or `2*` before a group, stays a word for
    // expandFastMathMacros; parseFloat would keep only the 0.4.
    return token;
  } else {
    const num = parseFloat(token);
    const result = isNaN(num) ? token : num;
    return result;
  }
}

function processArgStringTypes(args) {
  if (!Array.isArray(args)) {
    // Don't convert undefined to string - preserve it as undefined
    if (args === undefined) {
      return undefined;
    }
    return args?.toString();
  }
  return args.map((arg) => {
    // Remove both double quotes and single quotes
    if (typeof arg === "string" && 
        ((arg.startsWith('"') && arg.endsWith('"')) ||
         (arg.startsWith("'") && arg.endsWith("'")))) {
      return arg.slice(1, -1); // Remove quotes
    }
    return arg;
  });
}

// Words that mean "no background" in a `write` bg slot.
const NO_BACKGROUND_WORDS = new Set(["nil", "false", "transparent", "clear"]);

// Infix inside one token: `w/2-u*0.07` is (- (/ w 2) (* u 0.07)). Any number
// of operands; * / % bind tighter than + -, and each binds left to right. A
// leading `-` negates: `-u*0.4`. Math glued to a paren group arrives in
// pieces, `h/2+(sin f)*u` as ["h/2+", ["sin", "f"], "*u"]; MATH_OPEN,
// MATH_BRIDGE and MATH_SUFFIX are the pieces that glue on either side.
const MATH_OPERAND = String.raw`(?:\d+(?:\.\d+)?|\w+)`;
const MATH_MORE = String.raw`(?:\s*[+\-*/%]\s*${MATH_OPERAND})`;
const MATH_CHAIN = new RegExp(`^-?${MATH_OPERAND}${MATH_MORE}+$`);
const MATH_OPEN = new RegExp(`^-?${MATH_OPERAND}${MATH_MORE}*\\s*[+\\-*/%]$`); // `h/2+` before a group
const MATH_BRIDGE = new RegExp(`^[+\\-*/%](?:\\s*${MATH_OPERAND}\\s*[+\\-*/%])*$`); // `*` between two groups
// After a group, `*0.4` or `*u+3`. A leading `-` only with a number:
// `(sin f) -frame` is two arguments, not a subtraction.
const MATH_SUFFIX = new RegExp(`^(?:[+*/%]\\s*${MATH_OPERAND}${MATH_MORE}*|-\\d+(?:\\.\\d+)?)$`);
const MATH_OP = /^[+\-*/%]$/;
const mathTokens = (s) => s.match(/\d+(?:\.\d+)?|\w+|[+\-*/%]/g)
  .map((t) => (/^\d+(?:\.\d+)?$/.test(t) ? parseFloat(t) : t));
const leadingMath = (s) => { const t = mathTokens(s); return t[0] === "-" ? [0, ...t] : t; };
// [a, op, b, op, c, ...] → a prefix tree.
function infixTree(items) {
  const tight = (op) => op === "*" || op === "/" || op === "%";
  const terms = [items[0]], loose = [];
  for (let i = 1; i < items.length; i += 2) {
    if (tight(items[i])) terms.push([items[i], terms.pop(), items[i + 1]]);
    else loose.push(items[i]), terms.push(items[i + 1]);
  }
  return loose.reduce((left, op, i) => [op, left, terms[i + 1]], terms[0]);
}

function unquoteString(str) {
  // Handle both double quotes and single quotes
  if ((str.startsWith('"') && str.endsWith('"')) ||
      (str.startsWith("'") && str.endsWith("'"))) {
    return str.slice(1, -1);
  } else {
    return str;
  }
}

function existing(item) {
  return item !== undefined && item !== null;
}

function getNestedValue(obj, path) {
  return path?.split(".").reduce((acc, part) => acc && acc[part], obj);
}

function readLoggingFlag(value) {
  if (value === undefined || value === null) return undefined;
  if (typeof value === "boolean") return value;
  if (typeof value === "number") return value !== 0;
  if (typeof value === "string") {
    const normalized = value.trim().toLowerCase();
    if (!normalized) return undefined;
    if (["false", "0", "off", "no"].includes(normalized)) return false;
    if (["true", "1", "on", "yes"].includes(normalized)) return true;
  }
  return undefined;
}

function kidlispInkLoggingEnabled() {
  try {
    if (typeof globalThis !== "undefined") {
      const disable = readLoggingFlag(
        globalThis.AC_DISABLE_LINE_COLOR_LOGS ?? globalThis.AC_DISABLE_INK_COLOR_LOGS,
      );
      if (disable === true) return false;

      const enable = readLoggingFlag(
        globalThis.AC_LOG_LINE_COLORS ?? globalThis.AC_LOG_INK_COLORS,
      );
      if (enable !== undefined) return enable;
    }
    if (typeof process !== "undefined" && process?.env) {
      const { env } = process;
      const disable = readLoggingFlag(
        env.AC_DISABLE_LINE_COLOR_LOGS ?? env.AC_DISABLE_INK_COLOR_LOGS,
      );
      if (disable === true) return false;

      const enable = readLoggingFlag(
        env.AC_LOG_LINE_COLORS ?? env.AC_LOG_INK_COLORS,
      );
      if (enable !== undefined) return enable;
    }
  } catch (err) {
    // Ignore logging configuration errors
  }
  return true;
}

function kidlispInkLogPrefix() {
  try {
    if (typeof process !== "undefined" && process?.env?.AC_LOG_INK_LABEL) {
      return `[${process.env.AC_LOG_INK_LABEL}] `;
    }
    if (typeof globalThis !== "undefined" && globalThis.AC_LOG_INK_LABEL) {
      return `[${globalThis.AC_LOG_INK_LABEL}] `;
    }
  } catch (err) {
    // Swallow errors and fall through to empty prefix
  }
  return "";
}

function cloneValueForInkLog(value) {
  if (Array.isArray(value)) {
    return value.map((item) => cloneValueForInkLog(item));
  }
  if (value && typeof value === "object") {
    try {
      if (typeof structuredClone === "function") {
        return structuredClone(value);
      }
      return JSON.parse(JSON.stringify(value));
    } catch (err) {
      return { ...value };
    }
  }
  return value;
}

function formatInkLogValue(value) {
  const cloned = cloneValueForInkLog(value);

  const format = (val) => {
    if (val === undefined || val === null) return val;

    if (Array.isArray(val)) {
      const numeric = val.every((item) => typeof item === "number");
      if (numeric) {
        if (val.length === 4) return `rgba(${val.join(",")})`;
        if (val.length === 3) return `rgb(${val.join(",")})`;
        return `[${val.join(",")}]`;
      }
      if (val.length === 2 && typeof val[0] === "string" && typeof val[1] === "number") {
        return `${val[0]} @${val[1]}`;
      }
      return `[${val.map((item) => format(item)).join(", " )}]`;
    }

    if (val && typeof val === "object") {
      const hasRgb = ["r", "g", "b"].every((key) => typeof val[key] === "number");
      if (hasRgb) {
        const { r, g, b } = val;
        const a = typeof val.a === "number" ? val.a : 255;
        return `rgba(${r},${g},${b},${a})`;
      }
      if (typeof val.color === "string" && typeof val.alpha === "number") {
        return `${val.color} @${val.alpha}`;
      }
      try {
        const json = JSON.stringify(val);
        if (json && json.length <= 160) {
          return json;
        }
      } catch (err) {
        // fall through to default return
      }
    }

    return val;
  };

  return format(cloned);
}

// ⏱️ A loop deadline, for a host that runs someone else's program in a
// region (disk's `kidlisp()` with a `budget`). The host calls
// `loopDeadline(ms)` before it evaluates and `loopDeadline(0)` after, which
// answers whether a `repeat` was stopped at the deadline. There is one
// deadline for the thread, so a program's nested instances answer to it too.
let loopDeadlineAt = 0, loopTicks = 0, loopOverran = false;

function loopDeadline(ms) {
  const overran = loopOverran;
  loopDeadlineAt = ms > 0 ? performance.now() + ms : 0;
  loopTicks = 0;
  loopOverran = false;
  return overran;
}

// Asked on every turn of a loop; the clock is read once in 64 turns.
function pastLoopDeadline() {
  if (loopOverran) return true;
  if ((++loopTicks & 63) !== 0) return false;
  return (loopOverran = performance.now() > loopDeadlineAt);
}

// KidLisp Environment Class
class KidLisp {
  constructor({ execution = null } = {}) {
    if (execution !== null && !(execution instanceof KidLispExecution)) throw new TypeError("Expected a KidLispExecution context");
    this.execution = execution;
    this.ast = null; // Abstract syntax tree.
    this.networkCache = { sources: {} };
    this.globalDef = {};

    // Initialize audio-related global variables
    this.globalDef.amp = 0; // Current audio amplitude (0-10 scale)
    this.globalDef.leftAmp = 0; // Left channel amplitude (0-10 scale) 
    this.globalDef.rightAmp = 0; // Right channel amplitude (0-10 scale)
    this.globalDef.beat = 0; // Beat detection (0 or 1)
    this.globalDef.kick = 0; // Kick drum / beat detected (0 or 1)
    this.globalDef.mic = 0; // Microphone amplitude (0-1 scale, fun default when disconnected)
    // 👆 The hand. `down` is 1 while a finger is on the screen and 0 the instant it
    // leaves — the whole screen is a button, and this is how a piece knows it's
    // being pressed. Without it KidLisp could see a tap but never a RELEASE, so
    // "hold to do X" was unsayable.
    this.globalDef.down = 0; // 1 while pressed
    this.globalDef.penx = 0; // where the hand is
    this.globalDef.peny = 0;
    // Pools, hums, keys and the pad (kidlisp/PIECE-IL.md): bounded records,
    // sustained voices, and input a console has, read on the frame.
    this.pools = new Map();
    this.hums = new Map();
    this.killing = false;
    this.keysDown = new Set();
    this.padState = {};
    this.meshes = new Map();   // name → { id, verts, faces } (kidlisp-mesh.mjs)
    this.meshSerial = 0;
    this.camera27 = null;      // the frame's camera, the Xbox layout

    this.localEnvStore = [{}];
    this.localEnv = this.localEnvStore[0];
    this.localEnvLevel = 0;
    this.speechFrames = new Map();
    this.lastSpeechTime = -Infinity;
    this.tapper = null;
    this.hushAll();
    this.drawer = null;
    this.lifter = null;
    this.frameCount = 0; // Frame counter for timing functions
    this.lastSecondExecutions = {}; // Track last execution times for second-based timing
    this.instantTriggersExecuted = {}; // Track which instant triggers have already fired

    // Isolated random number generator state for each instance
    this.randomSeed = execution ? execution.seed : Date.now() + Math.random();
    this.randomState = this.randomSeed;

    // Cache state (URLs stored per instance)
    this.shortUrl = null; // Store cached short URL
    this.cachedCode = null; // Store cached code
    this.cachingInProgress = false; // Flag to prevent multiple cache requests

    // Embedded layers system
    this.embeddedLayers = [];
    this.embeddedLayerCache = new Map();
    this.embeddedSourceCache = new Map(); // Cache source code by cacheId to avoid duplicate fetches
    this.inclusionPath = [];
    this.inclusionErrors = new Set();

    // Embedded layer loading state tracking
    this.loadingEmbeddedLayers = new Set(); // Track which $codes are currently loading
    this.loadedEmbeddedLayers = new Set();  // Track which $codes have finished loading

    // Performance optimizations
    this.functionCache = new Map(); // Cache function lookups
    this.globalEnvCache = null; // Cache global environment
    this.embeddedApiCache = new Map(); // Cache embedded layer API objects

    // Screen dimension tracking for responsive cache invalidation
    this.lastScreenWidth = null;
    this.lastScreenHeight = null;

    // 🚀 ALPHA BUFFER CACHING: Cache alpha-adjusted buffers to avoid repeated allocations
    this.alphaBufferCache = new Map(); // size_alpha -> buffer

    // � BLEND CACHING: Cache final composite to avoid redundant alpha blending
    this.cachedComposite = null; // Cache final blended result
    this.compositeInvalidated = false; // Track when composite needs updating

    // �🔄 BUFFER POOLING: Reuse buffers to reduce GC pressure
    this.bufferPool = new Map(); // size -> [buffer1, buffer2, ...]
    this.maxPooledBuffers = 8; // Limit pool size to avoid memory bloat

    // 🔍 CONTRAST CACHING: Cache contrast operations to avoid redundant processing
    this.lastContrastArgs = null; // Track last contrast arguments
    this.contrastCacheInvalidated = true; // Track when contrast needs reapplication

    // Clear embedded layer cache on initialization/reload (after caches are initialized)
    this.clearEmbeddedLayerCache();
    this.clearBakedLayers();

    // Microphone state tracking
    this.microphoneConnected = false;
    this.microphoneApi = null;
    this.micPermissionRequested = false; // Track if we've logged permission request
    this.micDefaultMode = "sine"; // Default animation when disconnected: "sine", "noise", "pulse", or "static"

    // 📼 Tape embed state tracking
    this.tapeEmbeds = new Map(); // tapeCode -> { frames, frameIndex, isLoading, timing, width, height }
    this.tapeLoadingCallbacks = new Map(); // tapeCode -> [callbacks]
    this.tapeFrameBuffers = new Map(); // tapeCode -> buffer for pixel data
    
    this.fastPathFunctions = new Set([
      "line",
      "ink",
      "wipe",
      "backdrop",
      "box",
      "repeat",
      "bunch",
      "bake",
      "+",
      "-",
      "*",
      "/",
      "=",
      ">",
      "<",
      "mic",
      "paste",
      "stamp",
      "jump",
    ]); // Common functions for fast path
    // Reduce map allocations - reuse simple objects
    this.reusableTimingKey = ""; // Reuse string for timing keys  
    this.mathCache = new Map(); // Cache for math expressions
    this.sequenceCounters = new Map(); // Track sequence positions for ... function

    // Syntax highlighting state
    this.syntaxHighlightSource = null; // Source code for syntax highlighting
    this.expressionPositions = []; // Positions of expressions in source
    this.currentlyHighlighted = new Set(); // Currently highlighted expressions
    this.executionHistory = []; // History of executed expressions for flash effects
    this.currentExecutingExpression = null; // Currently executing expression
    this.lastExecutionTime = 0; // Last execution timestamp
    this.flashDuration = 500; // Duration for flash effects in milliseconds
    this.isEditMode = false; // Flag to disable transparency effects when editing in prompt

    // Console diagnostics (per-module) to avoid spamming unknown words every frame
    this.unknownWordsLogged = new Set();

    // Handle attribution cache
    this.cachedOwnerHandle = null; // Cache the resolved handle
    this.cachedOwnerSub = null; // Track which sub we cached the handle for

    // Melody state tracking
    this.clockSamples = new Map();
    this.melodies = new Map(); // Track active melodies
    this.melodyByString = new Map(); // melodyString -> melodyState (for source highlighting)
    this.melodyTimers = new Map(); // Track timing for each melody
    this._clockOffset = 0; // synced offset to the global AC time authority (ms)

    // Resolution state tracking
    this.halfResolutionApplied = false;
    this.thirdResolutionApplied = false;
    this.fourthResolutionApplied = false;
    this.resAsked = undefined;

    // Fill/Outline mode state (Processing-style)
    this.fillMode = true; // Default to fill (matches box's default behavior)

    // Once special form state tracking
    this.onceExecuted = new Set(); // Track which once blocks have been executed
    this.currentSource = null; // Track current source code to detect changes

    // Timing blink state tracking
    this.timingBlinks = new Map(); // Track timing expressions that should blink
    this.blinkDuration = 200; // Duration for timing blinks in milliseconds

    // Delay timer active periods tracking
    this.delayTimerActivePeriods = new Map(); // Track delay timers in their active display period
    this.delayTimerActiveDuration = 280; // Duration for delay timer active display in milliseconds (5 frames red + 12 frames colored = ~280ms at 60fps)

    // Active timing expressions tracking for syntax highlighting
    this.activeTimingExpressions = new Map(); // Track which timing expressions are currently active

    // Current timing context for conditional execution
    this.currentTimingContext = null; // Track timing context for embedded layer conditional execution

    // Syntax highlighting signals from execution
    this.syntaxSignals = new Map(); // Direct signals from evaluation: expressionId -> color
    this.expressionRegistry = new Map(); // Map AST expressions to unique IDs
    this.nextExpressionId = 0; // Counter for expression IDs

    // 🚨 Syntax error tracking for highlighting
    this.lastValidationErrors = null; // Array of validation error messages
    this.errorPositions = null; // Set of character positions with errors

    // 📺 Default FPS for KidLisp pieces
    this.targetFps = 60; // Default to 60fps unless overridden by (fps N) command
    this.forcedFps = null; // When set, ignores (fps N) calls from piece code

    // �🎯 Performance monitoring system
    this.perf = {
      enabled: false, // Toggle for performance monitoring
      showHUD: false, // Toggle for performance HUD overlay
      samples: 100, // Number of samples to keep for rolling averages
      lastLogTime: 0, // Last time we logged to console
      logInterval: 1000, // Log every 1 second
      history: [], // Historical snapshots for bar graph (keep last 20)

      // Timing categories
      timings: {
        parse: [], // Parse time samples
        evaluate: [], // Evaluation time samples
        render: [], // Render time samples (if available)
        total: [], // Total frame time samples
      },

      // Function call tracking
      functions: new Map(), // functionName -> { count, totalTime, avgTime }

      // Memory usage tracking
      memory: {
        ast: 0, // AST size estimate
        env: 0, // Environment size estimate
        cache: 0, // Cache size estimate
      },

      // Current frame stats
      current: {
        parseTime: 0,
        evaluateTime: 0,
        renderTime: 0,
        totalTime: 0,
        frameStart: 0,
      },

      // Rolling averages (calculated from samples)
      avg: {
        parse: 0,
        evaluate: 0,
        render: 0,
        total: 0,
        fps: 0,
      }
    };

    // Ink state management
    this.inkState = undefined; // Track KidLisp ink color (starts undefined)
    this.inkStateSet = false; // Track if ink has been explicitly set

    // Bake functionality state
    this.bakedLayers = []; // Store baked pixel buffers
    this.bakeCallCount = 0; // Track number of bake calls to prevent duplicates
    this.hasBakedContent = false; // Track if bake has been called (to enable drawing suppression)
    // this.suppressDrawingBeforeBake = false; // REMOVED: No longer suppressing pre-bake drawing
    this.postBakeLayer = null; // Persistent buffer for post-bake drawing commands
    this.frameRoutingContext = null; // Tracks screen routing between baked and overlay buffers within a frame

    // Performance monitoring
    this.performanceEnabled = false; // Enable/disable performance monitoring
    this.frameTimings = []; // Store recent frame timings
    this.evaluationCounts = new Map(); // Track evaluation counts per expression type
    this.totalEvaluations = 0; // Total evaluations this frame
    this.currentFrameStart = 0; // Start time of current frame

    // 🎯 Auto-density system for automatic performance scaling
    this.autoDensity = {
      enabled: false, // Toggle for auto-density scaling
      targetFpsMin: 30, // Minimum acceptable FPS (reduce density if below this)
      targetFpsMax: 55, // Target FPS ceiling (increase density if consistently above)
      densityMin: 0.5, // Minimum density (largest pixels)
      densityMax: 4, // Maximum density (smallest pixels) 
      densityStep: 0.5, // Step size for density changes
      stabilityFrames: 30, // Number of frames to average before adjusting
      cooldownFrames: 60, // Minimum frames between adjustments
      lastAdjustFrame: 0, // Frame count at last adjustment
      currentDensity: null, // Current density (null = use system default)
      fpsHistory: [], // Recent FPS samples for stability detection
      adjustmentCount: 0, // Count of density adjustments made
      direction: null, // 'up', 'down', or null - tracks trend
    };
  }

  // 🎯 Performance monitoring methods
  startPerformanceMonitoring() {
    this.perf.enabled = true;
    this.perf.showHUD = true;

    // Also enable graph performance tracking - try multiple approaches
    if (typeof window !== 'undefined') {
      // Try direct window access
      if (window.graphPerf) {
        window.graphPerf.enabled = true;
        // console.log("🎯 KidLisp + Graph performance monitoring enabled (window)");
      } else {
        // console.log("🎯 KidLisp performance monitoring enabled (window.graphPerf not found)");
      }
    }

    // Try global scope access
    if (typeof globalThis !== 'undefined' && globalThis.graphPerf) {
      globalThis.graphPerf.enabled = true;
      // console.log("🎯 Graph performance monitoring enabled (globalThis)");
    }

    // Try importing graph.mjs directly if available
    try {
      // Enable graph performance through module system if possible
      if (typeof graphPerf !== 'undefined') {
        graphPerf.enabled = true;
        // console.log("🎯 Graph performance monitoring enabled (direct)");
      }
    } catch (e) {
      // Module access not available
    }
  }

  stopPerformanceMonitoring() {
    this.perf.enabled = false;
    this.perf.showHUD = false;

    // Also disable graph performance tracking
    if (typeof window !== 'undefined' && window.graphPerf) {
      window.graphPerf.enabled = false;
    }
  }

  togglePerformanceHUD() {
    this.perf.showHUD = !this.perf.showHUD;
    if (this.perf.showHUD) {
      this.perf.enabled = true; // Enable tracking when HUD is shown
    }
    return this.perf.showHUD;
  }

  startFrame() {
    if (!this.perf.enabled) return;
    this.perf.current.frameStart = performance.now();
    // Reset rainbow cache for new frame to ensure color cycling
    resetRainbowCache();
  }

  endFrame() {
    if (!this.perf.enabled) return;
    const now = performance.now();
    this.perf.current.totalTime = now - this.perf.current.frameStart;
    this.addSample('total', this.perf.current.totalTime);
    this.updateAverages();
  }

  startTiming(category) {
    return performance.now();
  }

  endTiming(category, startTime) {
    if (!this.perf.enabled) return;
    const duration = performance.now() - startTime;
    this.perf.current[category + 'Time'] = duration;
    this.addSample(category, duration);
  }

  addSample(category, value) {
    if (!this.perf.timings[category]) return;
    this.perf.timings[category].push(value);
    if (this.perf.timings[category].length > this.perf.samples) {
      this.perf.timings[category].shift();
    }
  }

  updateAverages() {
    Object.keys(this.perf.timings).forEach(category => {
      const samples = this.perf.timings[category];
      if (samples.length > 0) {
        this.perf.avg[category] = samples.reduce((a, b) => a + b, 0) / samples.length;
      }
    });

    // Calculate FPS from total time
    if (this.perf.avg.total > 0) {
      this.perf.avg.fps = 1000 / this.perf.avg.total;

      // 🚀 PERFORMANCE: Share FPS with graph performance tracking for frame skipping
      if (globalThis.graphPerf) {
        globalThis.graphPerf.lastFPS = this.perf.avg.fps;
      }

      // 🎯 Auto-density check (if enabled)
      if (this.autoDensity.enabled) {
        this.checkAutoDensity(this.perf.avg.fps);
      }
    }
  }

  // 🎯 Auto-density system - automatically adjust pixel density based on FPS
  enableAutoDensity(options = {}) {
    this.autoDensity.enabled = true;
    this.perf.enabled = true; // Auto-density requires performance monitoring
    
    // Apply custom options
    if (options.targetFpsMin !== undefined) this.autoDensity.targetFpsMin = options.targetFpsMin;
    if (options.targetFpsMax !== undefined) this.autoDensity.targetFpsMax = options.targetFpsMax;
    if (options.densityMin !== undefined) this.autoDensity.densityMin = options.densityMin;
    if (options.densityMax !== undefined) this.autoDensity.densityMax = options.densityMax;
    if (options.densityStep !== undefined) this.autoDensity.densityStep = options.densityStep;
    
    // Initialize current density from window if not set
    if (this.autoDensity.currentDensity === null) {
      this.autoDensity.currentDensity = (typeof window !== 'undefined' && window.acPACK_DENSITY) || 2;
    }
    
    // console.log(`🎯 Auto-density enabled: target ${this.autoDensity.targetFpsMin}-${this.autoDensity.targetFpsMax} FPS, density ${this.autoDensity.densityMin}-${this.autoDensity.densityMax}`);
    return this;
  }

  disableAutoDensity() {
    this.autoDensity.enabled = false;
    // console.log('🎯 Auto-density disabled');
    return this;
  }

  checkAutoDensity(currentFps) {
    // Respect manual density override from Ctrl+/- or Ctrl+0
    if (typeof window !== 'undefined' && window.acAutoDensityOverride) {
      this.autoDensityOverride = true;
      this.autoDensity.enabled = false;
      return;
    }

    const ad = this.autoDensity;

    // Add current FPS to history
    ad.fpsHistory.push(currentFps);
    if (ad.fpsHistory.length > ad.stabilityFrames) {
      ad.fpsHistory.shift();
    }
    
    // Not enough samples yet
    if (ad.fpsHistory.length < ad.stabilityFrames) return;
    
    // Cooldown check - don't adjust too frequently
    if (this.frameCount - ad.lastAdjustFrame < ad.cooldownFrames) return;
    
    // Calculate average FPS over stability window
    const avgFps = ad.fpsHistory.reduce((a, b) => a + b, 0) / ad.fpsHistory.length;
    const currentDensity = ad.currentDensity || window.acPACK_DENSITY || 2;
    
    let newDensity = currentDensity;
    let reason = '';
    
    // Check if FPS is consistently below minimum threshold
    if (avgFps < ad.targetFpsMin) {
      // Performance is bad - reduce density (increase pixel size)
      newDensity = Math.max(ad.densityMin, currentDensity - ad.densityStep);
      reason = `FPS ${avgFps.toFixed(1)} < ${ad.targetFpsMin} min`;
      ad.direction = 'down';
    }
    // Check if FPS is consistently above maximum threshold
    else if (avgFps > ad.targetFpsMax && currentDensity < ad.densityMax) {
      // Performance is great - try increasing density (decrease pixel size)
      newDensity = Math.min(ad.densityMax, currentDensity + ad.densityStep);
      reason = `FPS ${avgFps.toFixed(1)} > ${ad.targetFpsMax} target`;
      ad.direction = 'up';
    }
    
    // Apply density change if needed
    if (newDensity !== currentDensity) {
      this.setDensity(newDensity);
      ad.lastAdjustFrame = this.frameCount;
      ad.adjustmentCount++;
      ad.fpsHistory = []; // Clear history after adjustment
      console.log(`🎯 Auto-density: ${currentDensity} → ${newDensity} (${reason})`);
    }
  }

  setDensity(newDensity) {
    // Round to nearest step
    newDensity = Math.round(newDensity / this.autoDensity.densityStep) * this.autoDensity.densityStep;
    newDensity = Math.max(this.autoDensity.densityMin, Math.min(this.autoDensity.densityMax, newDensity));
    
    this.autoDensity.currentDensity = newDensity;
    if (typeof window !== 'undefined') window.acPACK_DENSITY = newDensity;
    
    // Persist to localStorage
    try {
      localStorage.setItem('ac-density', newDensity.toString());
    } catch {}
    
    // Trigger reframe by posting message to main thread
    if (typeof window !== 'undefined') {
      // Signal bios to reframe with new density
      window.postMessage({ type: 'ac-density-change', density: newDensity }, '*');
    }
    
    return newDensity;
  }

  getAutoDensityStatus() {
    const ad = this.autoDensity;
    return {
      enabled: ad.enabled,
      currentDensity: ad.currentDensity || window.acPACK_DENSITY || 2,
      currentFps: this.perf.avg.fps,
      targetFpsMin: ad.targetFpsMin,
      targetFpsMax: ad.targetFpsMax,
      adjustmentCount: ad.adjustmentCount,
      direction: ad.direction,
    };
  }

  trackFunction(name, duration) {
    if (!this.perf.enabled) return;
    if (!this.perf.functions.has(name)) {
      this.perf.functions.set(name, { count: 0, totalTime: 0, avgTime: 0 });
    }
    const stats = this.perf.functions.get(name);
    stats.count++;
    stats.totalTime += duration;
    stats.avgTime = stats.totalTime / stats.count;

    // 🚨 Hot function detection - warn about excessive calls (disabled)
    if (false && stats.count > 0 && stats.count % 1000 === 0) {
      console.warn(`🔥 HOT FUNCTION: ${name} called ${stats.count} times (${stats.avgTime.toFixed(3)}ms avg)`);
    }
  }

  // 📊 Render performance HUD in top-right corner with tiny matrix font
  renderPerformanceHUD(api) {
    if (!this.perf.showHUD || !api.ink || !api.write || !api.box) return;

    // Log performance data every second
    const now = performance.now();
    if (now - this.perf.lastLogTime > this.perf.logInterval) {
      this.logPerformanceSnapshot();
      this.perf.lastLogTime = now;
    }

    const screen = api.screen || { width: 256, height: 256 };
    const hudWidth = 100;
    const hudHeight = 45; // Reduced for simplified stats display
    const x = screen.width - hudWidth - 2;
    const y = 2;

    // Semi-transparent background
    api.ink(0, 0, 0, 200);
    api.box(x - 1, y - 1, hudWidth + 2, hudHeight + 2, "fill");

    // Border
    api.ink(100, 255, 100, 255);
    api.box(x - 1, y - 1, hudWidth + 2, hudHeight + 2, "outline");

    // Performance stats text - simplified version
    let lineY = y + 1;
    const lineHeight = 8;

    // FPS with health color coding
    const fps = this.perf.avg.fps;
    const totalTime = this.perf.avg.total;

    // Color code FPS based on 60fps target: green >= 55, yellow >= 45, orange >= 30, red < 30
    let fpsColor = fps >= 55 ? [0, 255, 0] : fps >= 45 ? [255, 255, 0] : fps >= 30 ? [255, 165, 0] : [255, 0, 0];
    api.ink(fpsColor[0], fpsColor[1], fpsColor[2]);
    api.write(`FPS:${fps.toFixed(1)}`, { x, y: lineY }, undefined, undefined, false, "MatrixChunky8");
    lineY += lineHeight;

    // Logic time (parse + evaluate combined)
    api.ink(100, 200, 255);
    const logicTime = (this.perf.avg.parse || 0) + (this.perf.avg.evaluate || 0);
    api.write(`LOGIC:${logicTime.toFixed(1)}`, { x, y: lineY }, undefined, undefined, false, "MatrixChunky8");
    this.drawPerfBar(api, x + 48, lineY, logicTime, 8.0, 50, [100, 200, 255]); // 8ms max for logic
    lineY += lineHeight;

    // Paint time (render)
    api.ink(255, 100, 200);
    api.write(`PAINT:${this.perf.avg.render.toFixed(1)}`, { x, y: lineY }, undefined, undefined, false, "MatrixChunky8");
    this.drawPerfBar(api, x + 48, lineY, this.perf.avg.render, 6.0, 50, [255, 100, 200]); // 6ms max for painting
    lineY += lineHeight;

    // Memory usage
    const memEstimate = this.estimateMemoryUsage();
    api.ink(150, 150, 255);
    api.write(`MEMORY:${(memEstimate / 1024).toFixed(1)}KB`, { x, y: lineY }, undefined, undefined, false, "MatrixChunky8");
    lineY += lineHeight;

    // Overall health bar (simplified single indicator)
    api.ink(200, 200, 200);
    api.write(`HEALTH`, { x, y: lineY }, undefined, undefined, false, "MatrixChunky8");

    // Calculate overall health score (0-100)
    const fpsHealth = Math.min(100, (fps / 60) * 100);
    const timeHealth = Math.max(0, 100 - ((totalTime - 16.67) / 16.67) * 100);
    const memHealth = Math.max(0, 100 - Math.max(0, (memEstimate - 1024 * 1024) / (1024 * 1024)) * 100);
    const overallHealth = (fpsHealth + timeHealth + memHealth) / 3;

    // Color code health: green >= 80, yellow >= 60, orange >= 40, red < 40
    let healthColor = overallHealth >= 80 ? [0, 255, 0] : overallHealth >= 60 ? [255, 255, 0] : overallHealth >= 40 ? [255, 165, 0] : [255, 0, 0];
    this.drawPerfBar(api, x + 48, lineY, overallHealth, 100, 50, healthColor);
    lineY += lineHeight;

    // Historical performance bar graph (mini sparkline)
    if (this.perf.history.length > 1) {
      api.ink(80, 80, 80);
      api.write(`HIST`, { x, y: lineY }, undefined, undefined, false, "MatrixChunky8");

      const graphX = x + 20;
      const graphY = lineY + 2;
      const graphWidth = 70;
      const graphHeight = 6;

      // Draw background
      api.ink(20, 20, 20);
      api.box(graphX, graphY, graphWidth, graphHeight, "fill");

      // Draw FPS history bars (normalized to 60fps target)
      const barWidth = Math.max(1, Math.floor(graphWidth / this.perf.history.length));
      for (let i = 0; i < this.perf.history.length; i++) {
        const snapshot = this.perf.history[i];
        // Normalize to 60fps = full height, allow up to 75fps max display
        const normalizedFps = Math.min(75, snapshot.fps);
        const barHeight = Math.min(graphHeight, Math.max(1, (normalizedFps / 75) * graphHeight));
        const barX = graphX + (i * barWidth);
        const barY = graphY + graphHeight - barHeight;

        // 60fps-targeted color thresholds: green >= 55fps, yellow >= 45fps, orange >= 30fps, red < 30fps
        if (snapshot.fps >= 55) {
          api.ink(0, 255, 0);      // Green: excellent performance
        } else if (snapshot.fps >= 45) {
          api.ink(255, 255, 0);    // Yellow: good performance
        } else if (snapshot.fps >= 30) {
          api.ink(255, 165, 0);    // Orange: concerning performance
        } else {
          api.ink(255, 0, 0);      // Red: poor performance
        }

        api.box(barX, barY, Math.max(1, barWidth - 1), barHeight, "fill");
      }

      // Draw 60fps target line
      const targetY = graphY + graphHeight - Math.floor((60 / 75) * graphHeight);
      api.ink(128, 128, 128);
      api.box(graphX, targetY, graphWidth, 1, "fill");
    }
  }

  // Draw a tiny performance bar with 60fps-oriented health colors
  drawPerfBar(api, x, y, value, maxValue, width, baseColor) {
    const fillWidth = Math.min(width, (value / maxValue) * width);
    const fillRatio = value / maxValue;

    // Background bar
    api.ink(50, 50, 50);
    api.box(x, y + 2, width, 3, "fill");

    // Fill bar with health-based coloring
    if (fillWidth > 0) {
      let barColor;
      if (fillRatio <= 0.5) {
        // Green zone: 0-50% of budget is healthy
        barColor = [0, 255, 0];
      } else if (fillRatio <= 0.75) {
        // Yellow zone: 50-75% of budget is concerning
        barColor = [255, 255, 0];
      } else if (fillRatio <= 1.0) {
        // Orange zone: 75-100% of budget is problematic
        barColor = [255, 165, 0];
      } else {
        // Red zone: over budget is critical
        barColor = [255, 0, 0];
      }

      api.ink(barColor[0], barColor[1], barColor[2]);
      api.box(x, y + 2, fillWidth, 3, "fill");
    }

    // Overflow indicator if over max
    if (value > maxValue) {
      api.ink(255, 0, 0);
      api.box(x + width - 2, y + 1, 2, 5, "fill");
    }
  }

  // Estimate memory usage
  estimateMemoryUsage() {
    let size = 0;

    // AST size estimate (rough)
    size += JSON.stringify(this.localEnv || {}).length;

    // Timing data
    size += this.perf.timings.total.length * 8; // rough estimate

    // Function tracking
    size += this.perf.functions.size * 64; // rough estimate

    return size;
  }

  // Log performance snapshot to console and store in history
  logPerformanceSnapshot() {
    let totalFunctionCalls = 0;
    let graphCalls = 0;
    let apiCalls = 0;
    let userCalls = 0;
    let optCalls = 0;

    // Categorize function calls
    this.perf.functions.forEach((stats, name) => {
      totalFunctionCalls += stats.count;
      if (name.startsWith('api:')) {
        apiCalls += stats.count;
      } else if (name.startsWith('user:')) {
        userCalls += stats.count;
      } else if (name.startsWith('opt:')) {
        optCalls += stats.count;
      } else {
        // Global functions - likely graph functions
        graphCalls += stats.count;
      }
    });

    const parseTime = this.perf.avg.parse || this.perf.current.parseTime || 0;
    const evalTime = this.perf.avg.evaluate || this.perf.current.evaluateTime || 0;

    const snapshot = {
      time: new Date().toLocaleTimeString(),
      fps: this.perf.avg.fps,
      total: this.perf.avg.total,
      parse: parseTime,
      evaluate: evalTime,
      render: this.perf.avg.render,
      functions: totalFunctionCalls,
      memory: (this.estimateMemoryUsage() / 1024).toFixed(1)
    };

    // Log basic performance metrics
    // console.log(`🎯 PERF [${snapshot.time}]: FPS=${snapshot.fps.toFixed(1)} TOT=${snapshot.total.toFixed(1)}ms PAR=${snapshot.parse.toFixed(1)}ms EVL=${snapshot.evaluate.toFixed(1)}ms REN=${snapshot.render.toFixed(1)}ms`);

    // Log categorized function calls
    // console.log(`📊 CALLS: TOT=${totalFunctionCalls} GRAPH=${graphCalls} API=${apiCalls} USER=${userCalls} OPT=${optCalls} MEM=${snapshot.memory}KB`);

    // Log top function hotspots if we have many calls
    if (false && totalFunctionCalls > 1000) { // Disabled logging
      const sortedFunctions = Array.from(this.perf.functions.entries())
        .sort((a, b) => b[1].count - a[1].count)
        .slice(0, 8); // Top 8 most called functions

      console.log(`🔥 TOP HOTSPOTS:`);
      sortedFunctions.forEach(([name, stats], i) => {
        const callsPerSecond = Math.round(stats.count);
        const totalTime = stats.totalTime.toFixed(1);
        const category = name.startsWith('api:') ? '📱' : name.startsWith('user:') ? '👤' : name.startsWith('opt:') ? '⚡' : '🎨';
        console.log(`   ${i + 1}. ${category} ${name}: ${callsPerSecond} calls (${totalTime}ms total, ${stats.avgTime.toFixed(3)}ms avg)`);
      });

      // Log evaluation loop stats if we have them
      if (this.perf.evalCallCount > 0 || this.perf.bodyProcessCount > 0) {
        console.log(`🔄 LOOPS: evaluate() called ${this.perf.evalCallCount || 0} times, body processing ${this.perf.bodyProcessCount || 0} times`);
      }

      // Log graph performance if available (check global scope)
      if (false && typeof window !== 'undefined' && window.graphPerf) { // Disabled logging
        if (window.graphPerf.functions.size > 0) {
          const graphStats = window.graphPerf.getStats();
          console.log(`🎨 GRAPH HOTSPOTS:`);
          graphStats.slice(0, 5).forEach((stat, i) => {
            console.log(`   ${i + 1}. ${stat.name}: ${stat.count} calls (${stat.totalTime.toFixed(1)}ms total, ${stat.avgTime.toFixed(2)}ms avg, ${stat.maxTime.toFixed(2)}ms max)`);
          });
          window.graphPerf.reset();
        } else {
          // Debug: Check why graph performance isn't being tracked
          console.log(`🎨 GRAPH DEBUG: graphPerf enabled=${window.graphPerf.enabled}, functions.size=${window.graphPerf.functions.size}`);
        }
      } else {
        // console.log(`🎨 GRAPH DEBUG: window.graphPerf not available`);
      }

      // Reset counters after logging to get per-second rates
      this.perf.functions.clear();
      this.perf.evalCallCount = 0;
      this.perf.bodyProcessCount = 0;
    }

    // Store in history (keep last 20 snapshots)
    this.perf.history.push(snapshot);
    if (this.perf.history.length > 20) {
      this.perf.history.shift();
    }
  }

  // 🎯 Set API context for this KidLisp instance
  setAPI(api) {
    this.api = api;
    // Clear embedded API cache to force refresh with new system references
    this.embeddedApiCache.clear();
    // console.log("🎯 KidLisp API context updated");
  }

  // 🎚️ Slide update - re-parse and update AST without resetting state/layers
  // Used for real-time parameter tweaking in slide mode
  slideUpdate(source) {
    if (!source) return;
    
    try {
      // Parse the new source
      const parsed = this.parse(source);
      
      // Update AST and source tracking (but preserve everything else)
      this.ast = JSON.parse(JSON.stringify(parsed));
      this.currentSource = source;
      
      // 🎚️ CRITICAL: Clear layer0 so the new code renders fresh
      // Without this, old pixels persist and visual changes aren't visible
      if (this.layer0 && this.layer0.pixels) {
        this.layer0.pixels.fill(0);
      }
      
      // Also clear bake layers for clean slate
      if (this.bakes) {
        this.bakes = [];
        this.currentBakeIndex = -1;
      }
      
      // DON'T reset: globalDef, onceExecuted, timers, etc.
      // (but we DO clear visual layers for immediate feedback)
      
    } catch (e) {
      console.warn('🎚️ Slide update parse error:', e.message);
    }
  }

  // �🎵 Update audio-related global variables (called from pieces with audio data)
  updateAudioGlobals(audioData) {
    if (audioData && typeof audioData === 'object') {
      if (typeof audioData.amp === 'number') {
        this.globalDef.amp = audioData.amp;
      }
      if (typeof audioData.leftAmp === 'number') {
        this.globalDef.leftAmp = audioData.leftAmp;
      }
      if (typeof audioData.rightAmp === 'number') {
        this.globalDef.rightAmp = audioData.rightAmp;
      }
      if (typeof audioData.beat === 'number') {
        this.globalDef.beat = audioData.beat;
      }
      if (typeof audioData.kick === 'number') {
        this.globalDef.kick = audioData.kick;
      }
      // Frequency bands
      if (typeof audioData.bass === 'number') {
        this.globalDef.bass = audioData.bass;
      }
      if (typeof audioData.mid === 'number') {
        this.globalDef.mid = audioData.mid;
      }
      if (typeof audioData.treble === 'number') {
        this.globalDef.treble = audioData.treble;
      }
      if (typeof audioData.highMid === 'number') {
        this.globalDef.highMid = audioData.highMid;
      }
      if (typeof audioData.presence === 'number') {
        this.globalDef.presence = audioData.presence;
      }

      // Optional debug trace for matching embedded vs module global feeds.
      let shouldTraceEnv = false;
      try {
        shouldTraceEnv =
          (typeof globalThis !== "undefined" && globalThis.AC_KL_ENV_TRACE === true) ||
          (typeof localStorage !== "undefined" &&
            localStorage.getItem("ac:kidlisp:env-trace") === "1");
      } catch (_err) {
        shouldTraceEnv = false;
      }

      if (shouldTraceEnv) {
        const frame = Number.isFinite(this.frameCount) ? this.frameCount : 0;
        if (!this.lastEnvTraceFrame || frame - this.lastEnvTraceFrame >= 60) {
          const source = audioData.__source || "unknown";
          console.log("🧭 KL env globals", {
            source,
            frame,
            amp: this.globalDef.amp,
            leftAmp: this.globalDef.leftAmp,
            rightAmp: this.globalDef.rightAmp,
            beat: this.globalDef.beat,
            kick: this.globalDef.kick,
            bass: this.globalDef.bass,
            mid: this.globalDef.mid,
            treble: this.globalDef.treble,
            highMid: this.globalDef.highMid,
            presence: this.globalDef.presence,
            mic: this.globalDef.mic,
          });
          this.lastEnvTraceFrame = frame;
        }
      }
    }
  }

  // Reset all state for a fresh KidLisp instance
  reset(clearOnceExecuted = false, sourceChanged = false) {
    if (this.execution) this.randomState = this.randomSeed = this.execution.seed;
    this.richFlow?.stop();
    this.jsonData = new Map();
    this.richFlow = null;
    this.richFlowActive = false;
    // Reset core state
    this.ast = null;
    this.globalDef = {};

    // Initialize audio-related global variables
    this.globalDef.amp = 0; // Current audio amplitude (0-10 scale)
    this.globalDef.leftAmp = 0; // Left channel amplitude (0-10 scale) 
    this.globalDef.rightAmp = 0; // Right channel amplitude (0-10 scale)
    this.globalDef.beat = 0; // Beat detection (0 or 1)
    this.globalDef.kick = 0; // Kick drum / beat detected (0 or 1)
    this.globalDef.mic = 0; // Microphone amplitude (0-1 scale, fun default when disconnected)
    // Frequency band analysis (0-1 scale)
    this.globalDef.bass = 0; // Bass frequencies (20-250Hz)
    this.globalDef.mid = 0; // Mid frequencies (250-2000Hz)
    this.globalDef.treble = 0; // Treble frequencies (2000-20000Hz)
    this.globalDef.highMid = 0; // High-mid frequencies (1000-4000Hz)
    this.globalDef.presence = 0; // Presence frequencies (2500-5000Hz)
    // 👆 The hand. Re-declared here because reset() empties globalDef, and a piece
    // that reloads must still be able to feel you pressing it.
    this.globalDef.down = 0; // 1 while pressed
    this.globalDef.penx = 0; // where the hand is
    this.globalDef.peny = 0;
    // Pools, hums, keys and the pad (kidlisp/PIECE-IL.md): bounded records,
    // sustained voices, and input a console has, read on the frame.
    this.pools = new Map();
    this.hums = new Map();
    this.killing = false;
    this.keysDown = new Set();
    this.padState = {};

    this.localEnvStore = [{}];
    this.localEnv = this.localEnvStore[0];
    this.localEnvLevel = 0;
    this.tapper = null;
    this.drawer = null;
    this.lifter = null;
    this.frameCount = 0;
    this.speechFrames.clear();
    this.lastSpeechTime = -Infinity;

    // Keep first-line color state during reset (preserve for resize/reframe)
    // this.firstLineColor = null; // Don't reset - keep for background persistence

    // Reset timing state
    this.lastSecondExecutions = {};
    this.instantTriggersExecuted = {};

    // Reset cache state - but check global registry to prevent re-caching
    // For inline code executed from prompt, each execution creates a new instance
    // but if the source is already cached globally, we should restore that cache ID
    const globalCachedCode = this.currentSource ? getCachedCode(this.currentSource) : null;
    
    if (globalCachedCode) {
      // This source is already cached globally - restore cached state to prevent re-caching
      this.cachedCode = globalCachedCode;
      this.shortUrl = `aesthetic.computer/$${globalCachedCode}`;
    } else {
      // Not cached yet or no current source
      this.cachedCode = null;
      this.shortUrl = null;
    }

    // Track whether we've kicked off a cache request for this module
    this.cacheInitiated = false;

    // Reset microphone state
    this.microphoneConnected = false;
    this.microphoneApi = null;
    this.micPermissionRequested = false;

    // Reset performance caches
    this.functionCache.clear();
    this.globalEnvCache = null;
    this.mathCache.clear();
    this.sequenceCounters.clear();

    // Clear choice cache to prevent memory leaks
    if (this.choiceCache) {
      this.choiceCache.clear();
    }

    // Clear global function cache
    if (this.globalFunctionCache) {
      this.globalFunctionCache.clear();
    }

    // ⚡ PERFORMANCE: Don't automatically clear embedded layer cache on reset
    // This will be handled conditionally in module() based on source change
    // this.clearEmbeddedLayerCache(); // Moved to module() for conditional clearing

    // Reset embedded layer loading state only if source changed
    if (sourceChanged) {
      this.loadingEmbeddedLayers.clear();
      this.loadedEmbeddedLayers.clear();
    }

    // Reset syntax highlighting state
    this.syntaxHighlightSource = null;
    this.expressionPositions = [];
    this.currentlyHighlighted.clear();
    this.executionHistory = [];
    this.currentExecutingExpression = null;
    this.lastExecutionTime = 0;

    // Reset handle attribution cache
    this.cachedOwnerHandle = null;
    this.cachedOwnerSub = null;

    // Reset melody state
    this.clockSamples.clear();
    this.melodies.clear();
    this.tempoCurve = null;
    this._tempoKey = undefined;
    this.melodyTimers.clear();

    // Reset resolution state
    this.halfResolutionApplied = false;
    this.thirdResolutionApplied = false;
    this.fourthResolutionApplied = false;
    this.resAsked = undefined;

    // Reset fill/outline mode state
    this.fillMode = true; // Reset to fill (default)

    // Clear onceExecuted only when explicitly requested (when source changes)
    if (clearOnceExecuted) {
      this.onceExecuted.clear();
      // When source changes, clear all layers to start fresh
      if (sourceChanged) {
        this.layer0 = null;
        this.bakes = [];
        this.currentBakeIndex = -1;
      }
    }

    // Reset timing blink tracking
    this.timingBlinks.clear();

    // Reset delay timer active periods tracking
    this.delayTimerActivePeriods.clear();

    // Reset active timing expressions tracking
    this.activeTimingExpressions.clear();

    // Don't reset baked layers here - they should persist across frames like embedded layers
    // Baked layers are only cleared when source code changes (handled above in clearOnceExecuted block)

    // Reset deferred commands state
    this.postEmbedCommands = [];
    
    // 🎯 Reset post-composite commands (zoom/scroll/contrast that should affect the final composite)
    this.postCompositeCommands = [];

    // Reset persistence flag
    this.preserveLayer0NextFrame = false;

    // Reset buffer pool state
    this.bufferPool.clear();

    // Don't reset ink state during reset - preserve across frame transitions
    // this.inkState = undefined;
    // this.inkStateSet = false;

    // Reset per-module console diagnostics
    if (this.unknownWordsLogged) this.unknownWordsLogged.clear();

    // 🔧 Clear error states to allow recovery from syntax errors
    // This ensures that when new code is loaded, any stale error state from
    // previous code (like unmatched quotes) is cleared before parsing
    this.lastValidationErrors = null;
    this.lastParseError = null;
    this.errorPositions = null;
  }

  // Register an expression and get its unique ID
  registerExpression(expr) {
    // Create a stable key for the expression
    const key = JSON.stringify(expr);
    if (!this.expressionRegistry.has(key)) {
      this.expressionRegistry.set(key, this.nextExpressionId++);
    }
    return this.expressionRegistry.get(key);
  }

  // Signal syntax highlighting for an expression
  signalSyntaxHighlight(expr, color) {
    const id = this.registerExpression(expr);
    this.syntaxSignals.set(id, color);

    // Debug logging
    if (this.frameCount % 60 === 0) {
      // console.log(`📡 SYNTAX SIGNAL: expr ${id} -> ${color}`, expr);
    }
  }

  // Clear all syntax signals (called each frame)
  clearSyntaxSignals() {
    this.syntaxSignals.clear();
  }

  // Count active (non-cache-based) embedded layers for deferral logic
  countActiveEmbeddedLayers() {
    if (!this.embeddedLayers) return 0;
    return this.embeddedLayers.filter(layer => {
      // Skip cache-based embedded layers (same logic as renderEmbeddedLayers)
      return !(layer.originalCacheId && /^[0-9A-Za-z]{3,12}$/.test(layer.originalCacheId));
    }).length;
  }

  // Performance monitoring methods
  enablePerformanceMonitoring(enable = true) {
    this.performanceEnabled = enable;
    if (enable) {
      // console.log("🔬 KidLisp performance monitoring enabled");
    } else {
      // console.log("🔬 KidLisp performance monitoring disabled");
    }
  }

  startFrameTiming() {
    if (!this.performanceEnabled) return;
    this.currentFrameStart = performance.now();
    this.totalEvaluations = 0;
    this.evaluationCounts.clear();
  }

  endFrameTiming() {
    if (!this.performanceEnabled) return;
    const frameDuration = performance.now() - this.currentFrameStart;
    this.frameTimings.push(frameDuration);

    // Keep only last 60 frames for rolling average
    if (this.frameTimings.length > 60) {
      this.frameTimings.shift();
    }

    // Log performance stats every 60 frames (roughly 1 second at 60fps)
    if (this.frameTimings.length === 60) {
      const avgFrameTime = this.frameTimings.reduce((a, b) => a + b) / 60;
      const maxFrameTime = Math.max(...this.frameTimings);
      const minFrameTime = Math.min(...this.frameTimings);

      console.log(`🔬 KidLisp Performance (60 frames):
        Avg: ${avgFrameTime.toFixed(2)}ms, Min: ${minFrameTime.toFixed(2)}ms, Max: ${maxFrameTime.toFixed(2)}ms
        Total evaluations: ${this.totalEvaluations}
        Top expressions:`, Array.from(this.evaluationCounts.entries())
        .sort((a, b) => b[1] - a[1])
        .slice(0, 5));

      this.frameTimings = []; // Reset for next cycle
    }
  }

  trackEvaluation(type) {
    if (!this.performanceEnabled) return;
    this.totalEvaluations++;
    this.evaluationCounts.set(type, (this.evaluationCounts.get(type) || 0) + 1);
  }

  // Parse timing tokens used by syntax highlighting animation.
  // Supports second (0.5s, 1s...) and frame (1f, 2f...) forms.
  parseTimingTokenMeta(timingToken) {
    if (typeof timingToken !== "string") return null;

    let match = timingToken.match(/^(\d*\.?\d+)([sf])(\.\.\.?)$/);
    if (match) {
      const value = parseFloat(match[1]);
      if (!Number.isFinite(value)) return null;
      const unit = match[2];
      const intervalMs =
        unit === "s" ? value * 1000 : (value / 60) * 1000; // s vs frames(60fps)
      return {
        token: timingToken,
        value,
        unit,
        isCycle: true,
        isDelay: false,
        isInstant: false,
        intervalMs: Math.max(0, intervalMs)
      };
    }

    match = timingToken.match(/^(\d*\.?\d+)([sf])(!)?$/);
    if (match) {
      const value = parseFloat(match[1]);
      if (!Number.isFinite(value)) return null;
      const unit = match[2];
      const intervalMs =
        unit === "s" ? value * 1000 : (value / 60) * 1000; // s vs frames(60fps)
      return {
        token: timingToken,
        value,
        unit,
        isCycle: false,
        isDelay: true,
        isInstant: Boolean(match[3]),
        intervalMs: Math.max(0, intervalMs)
      };
    }

    return null;
  }

  getTimingIntervalMs(timingToken) {
    const timingMeta = this.parseTimingTokenMeta(timingToken);
    if (!timingMeta) return 1000;
    // Keep a sane floor for visualization so tiny intervals don't collapse into "always on".
    return Math.max(16, timingMeta.intervalMs);
  }

  getTimingBlinkProfile(timingToken) {
    const timingMeta = this.parseTimingTokenMeta(timingToken);
    if (!timingMeta) {
      return {
        isFast: false,
        intervalMs: 1000,
        pulseMs: 1000,
        blinkWindowMs: 80
      };
    }

    const intervalMs = Math.max(16, timingMeta.intervalMs);
    // "Tiny" includes sub-second + sub-frame timers; make these blink visibly and quickly.
    const isFast = intervalMs < 1000;

    if (!isFast) {
      return {
        isFast: false,
        intervalMs,
        pulseMs: intervalMs,
        blinkWindowMs: Math.min(200, Math.max(80, intervalMs * 0.25))
      };
    }

    // Fast timers get a dedicated blink pulse so very small intervals don't appear solid.
    const pulseMs = Math.max(60, Math.min(160, intervalMs * 4));
    const blinkWindowMs = Math.max(20, Math.min(80, pulseMs * 0.45));

    return {
      isFast: true,
      intervalMs,
      pulseMs,
      blinkWindowMs
    };
  }

  getTimingEditBlinkState(timingToken, now = this._now(), offsetMs = 0) {
    const profile = this.getTimingBlinkProfile(timingToken);
    const adjustedNow = now + offsetMs;
    const pulseMs = Math.max(1, profile.pulseMs);
    const phaseMs = ((adjustedNow % pulseMs) + pulseMs) % pulseMs;

    return {
      ...profile,
      phaseMs,
      isBlinking: phaseMs < profile.blinkWindowMs
    };
  }

  getTimingCyclePosition(timingToken, totalArgs, now = this._now(), offsetMs = 0) {
    if (!Number.isFinite(totalArgs) || totalArgs <= 0) return 0;
    const adjustedNow = now + offsetMs;
    const intervalMs = this.getTimingIntervalMs(timingToken);
    return Math.floor(adjustedNow / intervalMs) % totalArgs;
  }

  // Mark a timing expression as triggered for blinking
  markTimingTriggered(timingToken) {
    const now = performance.now();
    const blinkProfile = this.getTimingBlinkProfile(timingToken);
    const isDelayTimer = /^\d*\.?\d+[sf]!?$/.test(timingToken);
    const existingBlink = this.timingBlinks.get(timingToken);

    // Tiny timers can trigger every frame; preserve pulse anchor briefly so they visibly blink.
    if (
      blinkProfile.isFast &&
      existingBlink &&
      now - existingBlink.triggerTime < blinkProfile.pulseMs
    ) {
      this.timingBlinks.set(timingToken, {
        ...existingBlink,
        duration: Math.max(existingBlink.duration || 0, 200),
        blinkWindowMs: blinkProfile.blinkWindowMs,
        pulseMs: blinkProfile.pulseMs,
        isFast: true,
        isDelayTimer
      });
      return;
    }

    const flashDuration = isDelayTimer
      ? Math.max(200, blinkProfile.pulseMs)
      : this.blinkDuration;

    this.timingBlinks.set(timingToken, {
      triggerTime: now,
      duration: flashDuration,
      blinkWindowMs: blinkProfile.blinkWindowMs,
      pulseMs: blinkProfile.pulseMs,
      isFast: blinkProfile.isFast,
      isDelayTimer
    });
  }

  // Check if a timing token should be blinking
  isTimingBlinking(timingToken) {
    if (!this.timingBlinks.has(timingToken)) return false;

    const blinkInfo = this.timingBlinks.get(timingToken);
    const now = performance.now();
    const elapsed = now - blinkInfo.triggerTime;

    if (elapsed > blinkInfo.duration) {
      // Blink has expired, remove it
      this.timingBlinks.delete(timingToken);
      return false;
    }

    const blinkWindowMs = blinkInfo.blinkWindowMs ?? 80;

    // Tiny timers should pulse quickly instead of appearing permanently "on".
    if (blinkInfo.isFast) {
      const pulseMs = Math.max(1, blinkInfo.pulseMs ?? 120);
      const pulsePhase = elapsed % pulseMs;
      return pulsePhase < blinkWindowMs;
    }

    // For standard timers, keep one-shot flash behavior.
    const isDelayTimer = blinkInfo.isDelayTimer ?? /^\d*\.?\d+[sf]!?$/.test(timingToken);
    if (isDelayTimer) {
      return elapsed < blinkWindowMs;
    }

    return elapsed < blinkWindowMs;
  }

  // Scan source code for $codes and mark them as loading for syntax highlighting
  scanAndMarkEmbeddedCodes(source) {
    // Find all $codes in the source using regex
    const codeMatches = source.match(/\$[0-9A-Za-z]+/g);
    if (codeMatches) {
      codeMatches.forEach(fullCode => {
        const cacheId = fullCode.substring(1); // Remove $ prefix
        // Only mark as loading if not already loaded
        if (!this.loadedEmbeddedLayers.has(cacheId)) {
          // Code discovery debug log removed for performance
          this.loadingEmbeddedLayers.add(cacheId);
        }
      });

      // Start preloading all $codes in parallel for faster loading
      this.preloadEmbeddedCodes(codeMatches);
    }
  }

  // Preload all embedded codes in parallel for faster loading
  preloadEmbeddedCodes(codeMatches) {
    // Get unique cache IDs 
    const uniqueCacheIds = [...new Set(codeMatches.map(code => code.substring(1)))];

    // Filter out codes that are already cached or being fetched
    const needsFetching = uniqueCacheIds.filter(cacheId => {
      // Check instance cache first
      if (this.embeddedSourceCache.has(cacheId)) {
        this.loadingEmbeddedLayers.delete(cacheId);
        this.loadedEmbeddedLayers.add(cacheId);
        return false;
      }

      // Check global RAM cache
      if (globalCodeCache.has(cacheId)) {
        // Copy to instance cache for fast access
        this.embeddedSourceCache.set(cacheId, globalCodeCache.get(cacheId));
        this.loadingEmbeddedLayers.delete(cacheId);
        this.loadedEmbeddedLayers.add(cacheId);
        return false;
      }

      const fetchKey = `${cacheId}_fetching_source`;
      if (this.embeddedLayerCache.has(fetchKey)) {
        return false; // Already being fetched
      }

      return true;
    });

    if (needsFetching.length === 0) {
      // Cache status debug log removed for performance
      return;
    }

    // Parallel preloading debug log removed for performance

    // Use individual multi-level cache calls for better cache utilization
    // This allows each code to check IndexedDB individually before falling back to network
    needsFetching.forEach(cacheId => {
      const fetchKey = `${cacheId}_fetching_source`;
      this.embeddedLayerCache.set(fetchKey, true); // Mark as being fetched

      getCachedCodeMultiLevel(cacheId)
        .then(source => {
          // Clean up fetch marker
          this.embeddedLayerCache.delete(fetchKey);

          // Mark as loaded
          this.loadingEmbeddedLayers.delete(cacheId);
          this.loadedEmbeddedLayers.add(cacheId);

          // Cache the source if we got it
          if (source) {
            this.embeddedSourceCache.set(cacheId, source);
            // Preload status debug log removed for performance
          } else {
            console.warn(`❌ Failed to preload $code: ${cacheId}`);
          }
        })
        .catch(error => {
          console.error(`❌ Preload error for ${cacheId}:`, error);
          this.embeddedLayerCache.delete(fetchKey);
          this.loadingEmbeddedLayers.delete(cacheId);
        });
    });
  }

  // Mark a delay timer as entering its active display period
  markDelayTimerActive(timingToken) {
    const now = performance.now();
    this.delayTimerActivePeriods.set(timingToken, {
      activateTime: now,
      duration: this.delayTimerActiveDuration
    });
  }

  // Check if a delay timer is in its active display period
  isDelayTimerActive(timingToken) {
    if (!this.delayTimerActivePeriods.has(timingToken)) {
      return false;
    }

    const activeInfo = this.delayTimerActivePeriods.get(timingToken);
    const now = performance.now();
    const elapsed = now - activeInfo.activateTime;

    if (elapsed > activeInfo.duration) {
      // Active period has expired, remove it
      this.delayTimerActivePeriods.delete(timingToken);
      return false;
    }

    return true;
  }

  // Format an expression for HUD display (convert to readable text)
  formatExpressionForHUD(expr) {
    if (typeof expr === "string") {
      return expr;
    }
    if (typeof expr === "number") {
      return expr.toString();
    }
    if (Array.isArray(expr)) {
      // Convert array expressions to readable format like "(ink white)" or "(line)"
      if (expr.length === 0) return "()";
      if (expr.length === 1) return `(${expr[0]})`;

      // Format common patterns nicely
      const head = expr[0];
      const args = expr.slice(1);

      if (head === "ink" && args.length === 1) {
        return `(ink ${args[0]})`;
      }
      if (head === "line" && args.length === 0) {
        return "(line)";
      }
      if (head === "line" && args.length > 0) {
        return `(line ${args.join(" ")})`;
      }
      if (head === "box" && args.length === 0) {
        return "(box)";
      }
      if (head === "box" && args.length > 0) {
        return `(box ${args.join(" ")})`;
      }

      // Generic formatting: show first few items to keep it concise
      const displayArgs = args.slice(0, 3);
      const argsText = displayArgs.join(" ");
      const ellipsis = args.length > 3 ? "..." : "";
      return `(${head} ${argsText}${ellipsis})`;
    }

    // Fallback for other types
    return String(expr);
  }

  // Detect first-line color from AST without executing code
  detectFirstLineColor() {
    if (!this.ast) return;

    // Get the first item from the AST
    const firstItem = Array.isArray(this.ast) && this.ast.length > 0 ? this.ast[0] : this.ast;
    let colorName = null;

    // Check if it's a bare string color name or RGB value
    if (typeof firstItem === "string") {
      colorName = firstItem;
    }
    // Check if it's a single-argument function call like ["red"]
    else if (Array.isArray(firstItem) && firstItem.length >= 1 && typeof firstItem[0] === "string") {
      colorName = firstItem[0];
    }

    if (colorName) {
      // Check if it's an RGB string first (e.g., "255 0 0" or "255, 0, 0")
      if (isValidRGBString(colorName)) {
        const rgbValues = parseRGBString(colorName);
        if (rgbValues) {
          this.firstLineColor = rgbValues; // Store as [r, g, b] array

          // Always store local backup for worker fallback
          this.persistentFirstLineColor = rgbValues;

          // Store in persistent global storage (main thread only)
          if (typeof window !== 'undefined' && window.setPersistentFirstLineColor) {
            window.setPersistentFirstLineColor(rgbValues);
          } else if (typeof globalThis !== 'undefined' && globalThis.storePersistentFirstLineColor) {
            globalThis.storePersistentFirstLineColor(rgbValues);
          }
          return; // Early return after handling RGB
        }
      }

      // Color detection must not execute a program operation. Even a dummy
      // drawing API cannot prevent def/once/repeat from mutating instance state
      // or consuming randomness during boot.
      if (Object.hasOwn(cssColors, colorName) || colorName === "rainbow" || colorName === "zebra") {
        try {
          const result = cssColors[colorName] || colorName;

          // Check if the result is a valid color (array of RGB values, fade string, or rainbow/zebra)
          const isValidColor = Array.isArray(result) ||
            typeof result === "string" && (result.startsWith("fade:") || result === "rainbow" || result === "zebra");

          if (isValidColor) {
            // Only registered colors reach this branch.
            this.firstLineColor = colorName;

            // Always store local backup for worker fallback, regardless of global storage
            this.persistentFirstLineColor = colorName;

            // Store in persistent global storage (main thread only)
            if (typeof window !== 'undefined' && window.setPersistentFirstLineColor) {
              window.setPersistentFirstLineColor(colorName);
            } else if (typeof globalThis !== 'undefined' && globalThis.storePersistentFirstLineColor) {
              globalThis.storePersistentFirstLineColor(colorName);
            }
          }
        } catch (e) {
          // Persistent host storage is optional.
        }
      }
      // Check for color codes directly (c0, c1, etc.)
      else if (colorName.match(/^c\d+$/)) {
        const colorIndex = parseInt(colorName.substring(1));
        if (staticColorMap[colorIndex]) {
          this.firstLineColor = colorName;
          this.persistentFirstLineColor = colorName;
          
          if (typeof window !== 'undefined' && window.setPersistentFirstLineColor) {
            window.setPersistentFirstLineColor(colorName);
          }
        }
      }
      // Check for pattern codes directly (p0, p1, etc.)
      else if (colorName.match(/^p\d+$/)) {
        const patternIndex = parseInt(colorName.substring(1));
        // p0 = rainbow, p1 = zebra
        if (patternIndex === 0 || patternIndex === 1) {
          this.firstLineColor = colorName;
          this.persistentFirstLineColor = colorName;
          
          if (typeof window !== 'undefined' && window.setPersistentFirstLineColor) {
            window.setPersistentFirstLineColor(colorName);
          }
        }
      }
      // Also check if it's a fade string directly (like "fade:c0-c3")
      else if (colorName.startsWith("fade:")) {
        // Validate the fade string by trying to parse it
        const fadeColors = this.parseFadeString(colorName);
        if (fadeColors && fadeColors.length >= 2) {
          this.firstLineColor = colorName;

          // Store in persistent global storage
          if (typeof window !== 'undefined' && window.setPersistentFirstLineColor) {
            window.setPersistentFirstLineColor(colorName);
          }
        }
      }
    }
  }

  // Color a fade expression like "fade:red-blue-yellow" or "fade:red-blue:vertical" with each color in its own color
  colorFadeExpression(fadeToken) {
    if (!fadeToken.startsWith("fade:")) {
      return fadeToken; // Fallback to original token
    }

    const parts = fadeToken.split(":");
    if (parts.length < 2) {
      return fadeToken; // Invalid fade syntax
    }

    // Check for neat/dirty modifier and handle different positions (neat is now default)
    let isNeat = true;  // Changed: neat is now the default
    let colorPart = parts[1];
    let direction = parts[2];

    // Check for dirty modifier (disables neat)
    if (parts[1] === "dirty" && parts[2]) {
      // Format: fade:dirty:red-blue or fade:dirty:red-blue:vertical
      isNeat = false;
      colorPart = parts[2];
      direction = parts[3];
    } else if (parts[2] === "dirty") {
      // Format: fade:red-blue:dirty
      isNeat = false;
      direction = undefined;
    } else if (parts[3] === "dirty") {
      // Format: fade:red-blue:vertical:dirty
      isNeat = false;
      direction = parts[2];
    } else if (parts.includes("dirty")) {
      // Handle dirty anywhere in the string
      isNeat = false;
      // Remove dirty from parts and reconstruct
      const filteredParts = parts.filter(p => p !== "dirty");
      if (filteredParts.length >= 2) {
        colorPart = filteredParts[1];
        direction = filteredParts[2];
      }
    }
    // Also still support explicit 'neat' keyword for clarity (though it's the default)
    else if (parts[1] === "neat" && parts[2]) {
      // Format: fade:neat:red-blue or fade:neat:red-blue:vertical
      isNeat = true;
      colorPart = parts[2];
      direction = parts[3];
    } else if (parts[2] === "neat") {
      // Format: fade:red-blue:neat
      isNeat = true;
      direction = undefined;
    } else if (parts[3] === "neat") {
      // Format: fade:red-blue:vertical:neat
      isNeat = true;
      direction = parts[2];
    } else if (parts.includes("neat")) {
      // Handle neat anywhere in the string
      isNeat = true;
      // Remove neat from parts and reconstruct
      const filteredParts = parts.filter(p => p !== "neat");
      if (filteredParts.length >= 2) {
        colorPart = filteredParts[1];
        direction = filteredParts[2];
      }
    }

    const colorNames = colorPart.split("-");

    let result = "\\mediumseagreen\\fade\\lime\\:"; // "fade" in emerald, ":" in green

    // Add neat or dirty modifier if explicitly specified
    if (isNeat && parts.includes("neat")) {
      result += "\\cyan\\neat\\lime\\:"; // "neat" in cyan, ":" in green
    } else if (!isNeat) {
      result += "\\orange\\dirty\\lime\\:"; // "dirty" in orange, ":" in green
    }

    for (let i = 0; i < colorNames.length; i++) {
      const colorName = colorNames[i];

      // Get the color for this color name
      let colorValue = "white"; // Default fallback

      if (cssColors && cssColors[colorName]) {
        // Use the actual color if it's a valid CSS color
        const rgbColor = cssColors[colorName];
        if (Array.isArray(rgbColor) && rgbColor.length >= 3) {
          colorValue = `${rgbColor[0]},${rgbColor[1]},${rgbColor[2]}`;
        }
      } else if (colorName.match(/^c\d+$/)) {
        // Handle color codes like c0, c1, etc.
        const index = parseInt(colorName.substring(1));
        if (staticColorMap && staticColorMap[index]) {
          const rgbColor = staticColorMap[index];
          if (Array.isArray(rgbColor) && rgbColor.length >= 3) {
            colorValue = `${rgbColor[0]},${rgbColor[1]},${rgbColor[2]}`;
          }
        }
      } else if (colorName === "rainbow") {
        colorValue = "RAINBOW"; // Special case for rainbow
      } else if (colorName === "zebra") {
        colorValue = "ZEBRA"; // Special case for zebra
      }

      // Add the colored color name
      if (colorValue === "RAINBOW") {
        // Special rainbow handling
        const rainbowColors = ["red", "orange", "yellow", "lime", "blue", "purple", "magenta"];
        for (let charIndex = 0; charIndex < colorName.length; charIndex++) {
          const charColor = rainbowColors[charIndex % rainbowColors.length];
          result += `\\${charColor}\\${colorName[charIndex]}`;
        }
      } else if (colorValue === "ZEBRA") {
        // Special zebra handling (alternating black/white)
        const zebraColors = ["black", "white"];
        for (let charIndex = 0; charIndex < colorName.length; charIndex++) {
          const charColor = zebraColors[charIndex % zebraColors.length];
          result += `\\${charColor}\\${colorName[charIndex]}`;
        }
      } else {
        result += `\\${colorValue}\\${colorName}`;
      }

      // Add the dash separator in emerald (except for the last color)
      if (i < colorNames.length - 1) {
        result += "\\mediumseagreen\\-";
      }
    }

    // Add direction part if present
    if (direction) {
      result += "\\lime\\:"; // ":" in green

      // Check if direction is numeric (angle)
      const numericAngle = parseFloat(direction);
      if (!isNaN(numericAngle)) {
        result += `\\yellow\\${direction}`; // Numeric angle in yellow
      } else {
        result += `\\cyan\\${direction}`; // Named direction in cyan
      }
    }

    return result;
  }

  // Helper method to parse and validate fade strings
  // Helper method to validate if a string is a valid color
  isValidColorString(colorStr) {
    // Check CSS colors
    if (cssColors[colorStr]) return true;

    // Check color codes (c0, c1, etc.) using standardized mapping
    if (colorStr.match(/^c\d+$/)) {
      const index = parseInt(colorStr.substring(1));
      return staticColorMap[index] !== undefined;
    }

    // Check if it's rainbow or zebra
    if (colorStr === "rainbow" || colorStr === "zebra") return true;

    return false;
  }

  parseFadeString(fadeString) {
    if (!fadeString.startsWith("fade:")) return null;

    const parts = fadeString.split(":");
    if (parts.length < 2) return null;

    // Extract the colors segment, skipping modifiers like "neat" and "dirty"
    const modifiers = new Set(["neat", "dirty"]);
    let colorPart = null;

    for (let i = 1; i < parts.length; i += 1) {
      const segment = parts[i];
      if (!segment || modifiers.has(segment)) {
        continue;
      }
      colorPart = segment;
      break;
    }

    if (!colorPart) return null;

    const colorNames = colorPart.split("-");

    if (colorNames.length < 2) return null;

    const validColors = [];

    // Validate each color in the fade
    for (const colorName of colorNames) {
      if (this.isValidColorString(colorName)) {
        // Get the actual RGB values
        if (cssColors[colorName]) {
          validColors.push(cssColors[colorName]);
        } else if (colorName.match(/^c\d+$/)) {
          const index = parseInt(colorName.substring(1));
          if (staticColorMap[index]) {
            validColors.push(staticColorMap[index]);
          }
        } else if (colorName === "rainbow") {
          validColors.push([255, 0, 0]); // Just use red as representative
        } else if (colorName === "zebra") {
          validColors.push([0, 0, 0]); // Just use black as representative
        }
      } else {
        return null; // Invalid color
      }
    }

    const result = validColors.length >= 2 ? validColors : null;
    return result;
  }

  // Get the background fill color for reframe operations
  getBackgroundFillColor() {
    // If no color in current instance, try various fallbacks
    if (!this.firstLineColor) {
      // First try persistent storage from main thread (if available)
      if (typeof window !== 'undefined' && window.getPersistentFirstLineColor) {
        const persistentColor = window.getPersistentFirstLineColor();
        if (persistentColor) {
          this.firstLineColor = persistentColor; // Restore it to the instance
        }
      }

      // If still no color, try worker-local backup storage
      if (!this.firstLineColor && this.persistentFirstLineColor) {
        this.firstLineColor = this.persistentFirstLineColor;
      }

      // Final fallback: try global storage directly (globalThis)
      if (!this.firstLineColor && typeof globalThis !== 'undefined' && globalThis.getPersistentFirstLineColor) {
        const globalPersistentColor = globalThis.getPersistentFirstLineColor();
        if (globalPersistentColor) {
          this.firstLineColor = globalPersistentColor;
        }
      }

      // If still no color, try detecting it again from the current AST
      if (!this.firstLineColor && this.ast) {
        this.detectFirstLineColor();
      }
    }

    return this.firstLineColor;
  }

  // Clear KidLisp ink state (reset to undefined)
  clearInkState() {
    this.inkState = undefined;
    this.inkStateSet = false;
  }

  // Get current KidLisp ink state
  getInkState() {
    return this.inkStateSet ? this.inkState : undefined;
  }

  // Resolve a color name/value to RGBA array [r, g, b, a]
  // Used for safely filling buffers without calling wipe
  resolveColorToRGBA(color, api) {
    // If it's already an array, assume it's [r, g, b] or [r, g, b, a]
    if (Array.isArray(color)) {
      return color.length === 3 ? [...color, 255] : color;
    }
    
    // If it's a string color name
    if (typeof color === 'string') {
      // Check cssColors
      if (cssColors && cssColors[color]) {
        const rgb = cssColors[color];
        return Array.isArray(rgb) ? [...rgb, 255] : [rgb, rgb, rgb, 255];
      }
      
      // Check static color map (c0, c1, etc.)
      if (color.match(/^c\d+$/)) {
        const colorIndex = parseInt(color.substring(1));
        if (staticColorMap[colorIndex]) {
          const rgb = staticColorMap[colorIndex];
          return [...rgb, 255];
        }
      }
      
      // Check if it's an RGB string
      if (isValidRGBString(color)) {
        const rgb = parseRGBString(color);
        if (rgb) {
          return rgb.length === 3 ? [...rgb, 255] : rgb;
        }
      }
    }
    
    // Default to transparent black if we can't resolve it
    return [0, 0, 0, 0];
  }

  // Check if the AST contains microphone-related functions
  containsMicrophoneFunctions(ast) {
    if (!ast) return false;

    if (typeof ast === "string") {
      // Only 'mic' function requires microphone access
      // 'amplitude' is for speaker amplitude, not microphone
      return ast === "mic";
    }

    if (Array.isArray(ast)) {
      return ast.some((item) => this.containsMicrophoneFunctions(item));
    }

    return false;
  }

  // Optimize common patterns - this could be expanded for other patterns
  compileOptimizedRepeat(ast) {
    // Actually, let's disable optimization for rainbow/zebra ink to preserve correct behavior
    // The rainbow/zebra functions need to be called through the interpreter to work properly
    return null;

    /* Disabled optimization - keeping for reference
    // Look for pattern: (repeat height i (ink rainbow) (line 0 i width i))
    // More flexible pattern matching
    if (Array.isArray(ast) && ast.length >= 3 && ast[0] === 'repeat' && 
        ast[1] === 'height' && ast[2] === 'i') {
      
      // Check if there's a line drawing pattern in the body
      const hasLinePattern = ast.slice(3).some(item => 
        Array.isArray(item) && item[0] === 'line'
      );
      
      const hasRainbowInk = ast.slice(3).some(item =>
        Array.isArray(item) && item[0] === 'ink' && item.includes('rainbow')
      );
      
      if (hasLinePattern && hasRainbowInk) {
        // Return optimized JavaScript function that respects the rainbow ink
        return (api) => {
          perfStart('optimized-repeat');
          const height = api.screen?.height || 256;
          
          for (let i = 0; i < height; i++) {
            // Call rainbow for each line to get proper color variation
            api.ink?.(api.help?.rainbow?.() || [255, 0, 0]);
            api.line?.(0, i, api.screen?.width || 256, i);
          }
          perfEnd('optimized-repeat');
          return height; // Return number of lines drawn
        };
      }
    }
    return null;
    */
  }

  // Method to pre-compile AST for optimizations
  precompileAST(ast) {
    if (!Array.isArray(ast)) return ast;

    const optimized = [];
    for (const item of ast) {
      if (Array.isArray(item)) {
        const compiledOptimization = this.compileOptimizedRepeat(item);
        if (compiledOptimization) {
          optimized.push({ optimized: true, func: compiledOptimization });
        } else {
          // Apply macro expansion to convert fastmath expressions
          const expanded = this.expandFastMathMacros(item);
          optimized.push(this.precompileAST(expanded));
        }
      } else {
        // Apply macro expansion to atoms as well
        optimized.push(this.expandFastMathMacros(item));
      }
    }
    return optimized;
  }

  // Macro expansion step: convert fastmath expressions like "i*2" to ["*", "i", 2]
  expandFastMathMacros(expr) {
    if (typeof expr === "string") {
      // Check for parenthesized expressions like "(min width height)/250"
      const parenMatch = expr.match(
        /^(\([^)]+\))\s*([+\-*/%])\s*(\w+|\d+(?:\.\d+)?)$/,
      );
      if (parenMatch) {
        const [, parenExpr, op, right] = parenMatch;

        // Parse the parenthesized expression (strip outer parens and tokenize)
        const innerExpr = parenExpr.slice(1, -1).trim(); // Remove ( and )

        // Simple tokenization - split by spaces and convert to appropriate types
        const tokens = innerExpr.split(/\s+/).map((token) => {
          // Convert numeric tokens to numbers
          if (/^\d+(?:\.\d+)?$/.test(token)) {
            return parseFloat(token);
          }
          return token;
        });

        // Convert right operand to number if it's numeric
        const rightValue = /^\d+(?:\.\d+)?$/.test(right)
          ? parseFloat(right)
          : right;

        // Return the expanded prefix expression
        return [op, tokens, rightValue];
      }

      // Infix in one token, `i*2`, `w-S*2` or `w/2-u*0.07` (see infixTree).
      if (MATH_CHAIN.test(expr)) return infixTree(leadingMath(expr));
    } else if (Array.isArray(expr)) {
      // Math glued to paren groups, `(min w h)*0.4`, `h/2+(sin f)*u` or
      // `(sin f)*(cos f)`, arrives in pieces: put each run back together.
      const expanded = [];
      for (let i = 0; i < expr.length; i++) {
        const item = expr[i];
        let run;
        if (Array.isArray(item)) run = [this.expandFastMathMacros(item)];
        else if (i > 0 && typeof item === "string" && MATH_OPEN.test(item) && Array.isArray(expr[i + 1])) run = leadingMath(item);
        else {
          expanded.push(this.expandFastMathMacros(item));
          continue;
        }
        for (;;) {
          const next = expr[i + 1];
          const open = MATH_OP.test(run.at(-1));
          if (open && Array.isArray(next)) run.push(this.expandFastMathMacros(next));
          else if (!open && typeof next === "string" &&
            (MATH_SUFFIX.test(next) || (MATH_BRIDGE.test(next) && Array.isArray(expr[i + 2])))) run.push(...mathTokens(next));
          else break;
          i++;
        }
        expanded.push(run.length === 1 ? run[0] : infixTree(run));
      }
      return expanded;
    }

    // Return unchanged if no expansion needed
    return expr;
  }

  // Update browser URL to show the short $prefixed code
  updateBrowserUrl(shortCode, api) {
    try {
      // Skip in pack mode (sandboxed iframe with origin 'null')
      if (typeof window !== 'undefined' && (window.acPACK_MODE || window.location?.origin === 'null')) {
        return;
      }
      // Only update if we're in a browser environment and not in an iframe
      if (typeof window !== 'undefined' && window.history && window.location && !api.net?.iframe) {
        const currentPath = window.location.pathname;
        const newPath = `/$${shortCode}`; // Add $ prefix for cached codes

        // Only update if the path is different to avoid unnecessary history entries
        if (currentPath !== newPath) {
          // Use replaceState to avoid creating a new history entry
          window.history.replaceState(null, '', newPath);
          console.log(`%c🔗 ${newPath}`, 'color: #3F51B5; font-weight: bold;');
        }
      }
    } catch (error) {
      console.warn('Failed to update browser URL:', error);
    }
  }

  // Generate QR code as a data URI for a given code
  async generateQRDataUri(code) {
    try {
      const url = `https://aesthetic.computer/$${code}`;
      const { ErrorCorrectLevel } = await import("../dep/@akamfoad/qr/qr.mjs");
      const cells = qr(url, { errorCorrectLevel: ErrorCorrectLevel.M }).modules;
      
      const cellSize = 4; // 4px per cell for better visibility in small size
      const qrSize = cells.length * cellSize;
      
      // Check if we're in a browser environment
      if (typeof document === 'undefined') {
        console.warn('⚠️ QR generation requires browser environment (document not available)');
        return null;
      }
      
      // Create a canvas to render the QR code
      const canvas = document.createElement('canvas');
      canvas.width = qrSize;
      canvas.height = qrSize;
      const ctx = canvas.getContext('2d');
      
      // Draw QR code
      for (let y = 0; y < cells.length; y++) {
        for (let x = 0; x < cells.length; x++) {
          const isBlack = cells[y][x];
          ctx.fillStyle = isBlack ? 'black' : 'white';
          ctx.fillRect(x * cellSize, y * cellSize, cellSize, cellSize);
        }
      }
      
      // Convert canvas to data URI
      return canvas.toDataURL('image/png');
    } catch (error) {
      console.warn('Failed to generate QR data URI:', error);
      return null;
    }
  }

  // Cache kidlisp source code for QR generation
  async cacheKidlispSource(source, api) {
    // Skip caching for .lisp files since they're already stored as files
    if (this.isLispFile) {
      return;
    }

    // Skip if already cached (check both instance and global registry) or caching is in progress
    const alreadyCached = this.cachedCode || getCachedCode(source);
    if (alreadyCached || isCachingInProgress(source)) {
      return;
    }

    // Check if caching is enabled from store (default: true)
    const cacheEnabled = api.store?.["kidlisp:cache-enabled"] !== false;

    // console.log("🔍 Cache Debug:", {
    //   cacheEnabled,
    //   source: source?.substring(0, 50),
    //   sourceLength: source?.length,
    //   isLispFile: this.isLispFile,
    //   alreadyCached: this.cachedCode,
    //   cachingInProgress: this.cachingInProgress
    // });

    // Skip caching if disabled or no source
    if (!cacheEnabled || !source || source.trim().length === 0) {
      // console.log("❌ Skipping cache - disabled or no source");
      return;
    }

    // Set global flag to prevent multiple requests for the same source
    setCachingInProgress(source, true);

    try {
      // console.log("🚀 Starting cache request for:", source.substring(0, 50));

      // Skip API calls in OBJKT mode (offline packages)
      const isObjktMode = checkPackMode();

      // Force console logging to debug OBJKT mode detection
      if (isObjktMode) {
        // Generate a simple hash-based code for OBJKT mode
        const simpleHash = source.split('').reduce((a, b) => {
          a = ((a << 5) - a) + b.charCodeAt(0);
          return a & a;
        }, 0);
        const teiaCode = Math.abs(simpleHash).toString(36).substring(0, 8);
        this.shortUrl = `teia/$${teiaCode}`;
        this.cachedCode = teiaCode;
        setCachedCode(source, teiaCode);
        setCachingInProgress(source, false); // Clear the global flag
        return;
      }

      // Skip caching in SPIDER mode (read-only IPFS environment)
      if (typeof window !== 'undefined' && window.acSPIDER) {
        // Generate a simple hash-based code for SPIDER mode
        const simpleHash = source.split('').reduce((a, b) => {
          a = ((a << 5) - a) + b.charCodeAt(0);
          return a & a;
        }, 0);
        const spiderCode = Math.abs(simpleHash).toString(36).substring(0, 8);
        this.shortUrl = `spider/$${spiderCode}`;
        this.cachedCode = spiderCode;
        setCachedCode(source, spiderCode);
        setCachingInProgress(source, false); // Clear the global flag
        return;
      }

      // Skip caching if nocache parameter is present (e.g., for kidlisp.com editor)
      // Check both window (main thread) and self (worker) locations
      const loc = typeof window !== 'undefined' ? window.location : (typeof self !== 'undefined' ? self.location : null);
      if (loc) {
        const urlParams = new URLSearchParams(loc.search);
        if (urlParams.has('nocache')) {
          setCachingInProgress(source, false); // Clear the global flag
          return;
        }
      }

      // Use standard fetch with proper headers (like other API calls)
      const headers = { "Content-Type": "application/json" };

      try {
        // First check for token passed from kidlisp.com (via postMessage)
        let token = api.kidlispAuthToken;
        
        // If not, try to get from authorize() (for native AC login)
        if (!token) {
          token = await api.authorize(); // Get user token
        }
        
        if (token) {
          headers.Authorization = `Bearer ${token}`;
          log.auth.debug("Using auth token for store-kidlisp");
        }
      } catch (err) { } // Handled up-stream

      const endpoints = ['/api/store-kidlisp'];

      // When running on localhost/dev, add production fallback endpoints to work around 503s
      if (typeof window !== 'undefined') {
        const originHost = window.location?.host || '';
        if (!originHost.includes('aesthetic.computer')) {
          endpoints.push('https://aesthetic.computer/api/store-kidlisp');
        }
      } else {
        endpoints.push('https://aesthetic.computer/api/store-kidlisp');
      }

      let response;
      let lastError;

      for (const endpoint of endpoints) {
        const attemptLabel = endpoint.includes('aesthetic.computer') ? 'production' : 'local';
        log.store.debug(`store-kidlisp attempt (${attemptLabel}):`, endpoint);
        
        // Debug: Log what source is being cached (especially for createCode requests)
        if (api.kidlispCreateCode) {
          console.log('💾 Caching NEW code:', {
            sourceLength: source.length,
            sourcePreview: source.substring(0, 100),
            endpoint: endpoint
          });
        }
        
        try {
          const attempt = await fetch(endpoint, {
            method: 'POST',
            headers,
            body: JSON.stringify({ source })
          });

          if (attempt.ok) {
            response = attempt;
            log.store.success(`store-kidlisp success via ${attemptLabel}`);
            break;
          }

          lastError = new Error(`HTTP ${attempt.status}: ${attempt.statusText || 'Unknown'} (${endpoint})`);
          log.store.warn(`store-kidlisp ${attemptLabel} failed:`, attempt.status, attempt.statusText);
        } catch (err) {
          lastError = err;
          log.store.warn(`store-kidlisp ${attemptLabel} fetch error:`, err?.message || err);
        }
      }

      if (response?.ok) {
        const data = await response.json();
        // console.log("📥 Cache data:", data);

        this.shortUrl = `aesthetic.computer/$${data.code}`;

        // Store the short URL for QR generation
        this.cachedCode = data.code;

        // Store in global registry for access from disk.mjs
        setCachedCode(source, data.code);

        // console.log("✅ Cache successful, stored code:", data.code);

        // Use the day-themed logging from headers.mjs
        // Pass quiet:true when in kidlisp.com iframe context to avoid verbose source code logs
        const { logKidlispCode } = await import('./headers.mjs');
        logKidlispCode(source, data.code, api.dark, { quiet: api.inIframe });

        // If createCode flag is set (from kidlisp.com editor), send response back to parent
        if (api.kidlispCreateCode) {
          console.log('🚀 createCode flag detected, sending code to parent...');
          console.log('📦 Code to send:', data.code);

          // Skip QR code generation in kidlisp.com editor (not needed and causes errors in worker context)
          let qrDataUri = null;
          
          // Send messages via the send API (works in worker context)
          if (api.send) {
            // Send kidlisp-code-created message
            api.send({
              type: 'post-to-parent',
              content: {
                type: 'kidlisp-code-created',
                code: data.code,
                qr: qrDataUri
              }
            });
            
            // Also send setCode message with the new code
            api.send({
              type: 'post-to-parent',
              content: {
                type: 'setCode',
                value: data.code,
                qr: qrDataUri
              }
            });
            
            console.log('✅ Messages sent to parent via api.send');
          } else {
            console.warn('⚠️ api.send not available');
          }
          
          // Clear the flag (note: this only clears it on the current frame's API copy)
          // To properly clear it, we should probably rely on the reload mechanism resetting it
          // or just let the caching check prevent re-sending.
        }

        // Update browser URL to show the short code
        this.updateBrowserUrl(data.code, api);
      } else {
        log.store.warn('store-kidlisp failed on all endpoints:', lastError?.message || lastError);

        // As a fallback, generate a deterministic local code so QR overlay still works offline/dev
        const fallbackCode = Math.abs(source.split('').reduce((hash, ch) => {
          hash = ((hash << 5) - hash) + ch.charCodeAt(0);
          return hash & hash;
        }, 0)).toString(36).substring(0, 8);

        this.shortUrl = `local/$${fallbackCode}`;
        this.cachedCode = fallbackCode;
        setCachedCode(source, fallbackCode);
        log.store.warn(`Using local fallback code $${fallbackCode} (not stored remotely)`);
      }
    } catch (error) {
      // console.log("❌ Cache error:", error);
      // Silently handle caching failures - auth issues are common and not critical  
      // console.warn('Failed to cache kidlisp:', error.message || error);
    } finally {
      // Always clear the global flag when done (success or failure)
      setCachingInProgress(source, false);
    }
  }

  // Parse and evaluate a lisp source module
  // into a running aesthetic computer piece.
  module(source, isLispFile = false) {
    // Add recursion protection for $code substitutions
    if (!this.codeSubstitutionDepth) this.codeSubstitutionDepth = 0;
    if (this.codeSubstitutionDepth > 5) {
      console.warn(`❌ KidLisp: Maximum $code substitution depth exceeded, preventing infinite recursion`);
      return null;
    }

    // Reset zebra cache at the start of each module execution
    resetZebraCache();

    // Check if source has changed - if so, reset once state
    const sourceChanged = this.currentSource !== source;
    this.currentSource = source;

    // Reset all state for fresh instance when loading a new module
    // For prompt executions (!isLispFile), always clear onceExecuted for fresh runs
    // For file executions (isLispFile), only clear onceExecuted when source changes
    const shouldClearOnce = !isLispFile || sourceChanged;
    this.reset(shouldClearOnce, sourceChanged);

    // Clear first-line color when loading new code, but preserve persistent backup
    this.firstLineColor = null;
    // Note: Keep this.persistentFirstLineColor for fallback during reframe

    // Store flag to skip caching for .lisp files
    this.isLispFile = isLispFile;

    // Clear embedded layer cache when loading a module, UNLESS explicitly preserving them
    // (e.g., during stateless frame-by-frame rendering where layers are restored from disk)
    if (!this.preserveEmbeddedLayers) {
      this.clearEmbeddedLayerCache();
      // Only clear baked layers when source actually changes
      // This ensures baked layers persist across frames for animations
      if (sourceChanged) {
        this.clearBakedLayers();
      }
    } else {
      console.log(`🔒 HEADLESS: Preserving ${this.embeddedLayers?.length || 0} embedded layers (preserveEmbeddedLayers=true)`);
    }

    // Source logging removed for performance
    // console.log("🟪");
    // console.log(source);

    // Log source with square brackets for easy copying
    // console.log("�");
    // console.log(source);
    // console.log("�");
    
    // 🌀 CHAOS MODE DETECTION
    // Check if the source looks like random/invalid input before attempting to parse.
    // If chaotic, we'll generate visual output instead of spamming error messages.
    const chaosResult = isChaoticSource(source);
    if (chaosResult.isChaotic) {
      console.log(`🌀 Chaos mode detected (${Math.round(chaosResult.confidence * 100)}% confidence): ${chaosResult.reason}`);
      // Store chaos info for the evaluator to use
      this.chaosMode = {
        active: true,
        source: source,
        confidence: chaosResult.confidence,
        reason: chaosResult.reason,
        stats: chaosResult.stats
      };
      // Return a minimal valid AST that will trigger chaos rendering
      // The evaluator will check this.chaosMode and produce visuals
      return [['__chaos__', source]];
    }
    this.chaosMode = null; // Clear chaos mode for valid code
    
    perfStart("parse");
    const parsed = this.parse(source);
    perfEnd("parse");

    // 🔍 Special case: If the program consists of only a single $code atom or function call,
    // fetch the cached source and substitute it instead of navigating
    // BUT: Skip this in embedded contexts to prevent infinite recursion
    // console.log(`🔍 Checking for single $code - embedded context: ${this.isEmbeddedContext}, parsed length: ${parsed.length}`);
    if (parsed.length === 1) {
      // console.log(`🔍 Single expression detected:`, parsed[0]);
    }

    if (!this.isEmbeddedContext &&
      parsed.length === 1 &&
      // Only substitute if it's a bare $code reference, not a function call with args
      ((typeof parsed[0] === 'string' && parsed[0].startsWith('$')) ||
        (Array.isArray(parsed[0]) && parsed[0].length === 1 &&
          typeof parsed[0][0] === 'string' && parsed[0][0].startsWith('$')))) {

      const cacheCode = typeof parsed[0] === 'string' ? parsed[0] : parsed[0][0];
      const cacheId = cacheCode.slice(1); // Remove $ prefix

      console.log(`🔗 KidLisp: Detected single $code (${cacheCode}), fetching cached source...`);

      // Validate cache ID pattern (relaxed for development - 3+ chars, alphanumeric)
      if (/^[0-9A-Za-z]{3,12}$/.test(cacheId)) {
        try {
          // Attempt to fetch cached source synchronously from memory cache first
          if (globalCodeCache.has(cacheId)) {
            const cachedSource = globalCodeCache.get(cacheId);
            console.log(`✅ Found cached source in memory for ${cacheCode}, substituting...`);
            // Recursively parse the cached source with depth tracking
            this.codeSubstitutionDepth++;
            const result = this.module(cachedSource, isLispFile);
            this.codeSubstitutionDepth--;
            return result;
          } else {
            // If not in memory cache, start async fetch but return navigation for now
            // This maintains backward compatibility while we implement full async support
            // BUT: Skip network fetching in embedded contexts to prevent spam
            if (this.isEmbeddedContext) {
              console.warn(`⚠️ $code ${cacheCode} not in cache and embedded context - skipping network fetch`);
              // For embedded contexts, just treat as regular code and continue
            } else {
              console.log(`⏳ Cache not in memory for ${cacheCode}, starting async fetch...`);
              getCachedCodeMultiLevel(cacheId).then(cachedSource => {
                if (cachedSource) {
                  console.log(`✅ Loaded ${cacheCode} from network/storage, cached for future use`);
                  // Cache for next time
                  globalCodeCache.set(cacheId, cachedSource);
                }
              }).catch(error => {
                console.warn(`❌ Failed to load cached source for ${cacheCode}:`, error);
              });

              // For now, fall back to navigation behavior
              if (typeof window !== 'undefined') {
                console.log(`🔍 DEBUG: Navigating to ${cacheCode} (window exists)`);
                window.location.href = `/${cacheCode}`;
                return null; // Return null to indicate this piece should not run
              } else {
                console.log(`🔍 DEBUG: No window object, not navigating (returning null anyway to prevent running stale code)`);
                return null; // Return null even in worker context
              }
            }
          }
        } catch (error) {
          console.warn(`❌ Error processing ${cacheCode}:`, error);
          // Fall back to navigation behavior
          if (typeof window !== 'undefined') {
            window.location.href = `/${cacheCode}`;
            return null;
          }
        }
      } else {
        console.warn(`❌ Invalid cache ID format: ${cacheId}`);
        // Fall back to navigation behavior for invalid IDs
        if (typeof window !== 'undefined') {
          window.location.href = `/${cacheCode}`;
          return null;
        }
      }
    }

    perfStart("ast-copy");
    this.ast = JSON.parse(JSON.stringify(parsed)); // Deep copy of original source. 🙃
    perfEnd("ast-copy");

    // Precompile optimizations
    perfStart("precompile");
    this.ast = this.precompileAST(this.ast);
    perfEnd("precompile");

    // The closure compiler (kidlisp-compile.mjs): on by a `; @compile`
    // directive in the source or globalThis.__kidlispCompile. A program it
    // cannot take runs on the interpreter as before.
    this.compiled = null;
    // `; @gpu` (with `; @compile`): the compiled program records its drawing
    // into a frame buffer the host draws with WebGPU (lib/gpu-frame.mjs), when
    // the host has a renderer; otherwise it draws on the CPU as usual.
    this.gpuFrame = /^\s*;\s*@gpu\b/m.test(source) ? new GpuFrame() : null;
    this.gpuActive = false;
    if (/^\s*;\s*@compile\b/m.test(source) || globalThis.__kidlispCompile === true) {
      try { this.compiled = compileProgram(this.ast, this); }
      catch (error) { console.warn("KidLisp compile fell back to the interpreter: " + (error?.message || error)); }
    }

    // Initialize syntax highlighting
    this.initializeSyntaxHighlighting(source);

    // Clear handle attribution cache for new module
    this.cachedOwnerHandle = null;
    this.cachedOwnerSub = null;

    /*if (VERBOSE)*/ // console.log("🐍 Snake:", parsed);

    let emojiReady = /[^\x00-\x7f]/.test(source) ? prepareEmoji(parsed.flat(Infinity).filter(v => typeof v === "string").join("\n")) : undefined;
    emojiReady?.then(() => { emojiReady = null; });

    // 🧩 Piece API
    return {
      boot: ({ wipe, params, clock, screen, sound, delay, pieceCount, net, backgroundFill, fps, colon }) => {
        // Store API reference for reframe operations
        this.lastUsedApi = { wipe, params, clock, screen, sound, delay, pieceCount, net, backgroundFill, fps };

        // Resync clock for accurate timing (like clock.mjs does)
        clock?.resync?.();

        // Preload MatrixChunky8 font for QR code generation in KidLisp pieces
        net?.preloadTypeface?.("MatrixChunky8");

        // 🎬 Reset FPS state for each new piece (fixes persistence across merry jumps)
        this.forcedFps = null;
        this.targetFps = 60;

        // 🎯 Check for forced fps from colon param (e.g., $noc:24)
        // A purely numeric colon[0] overrides any (fps N) calls inside the piece
        if (colon && colon.length > 0) {
          const colonFps = parseFloat(colon[0]);
          if (!isNaN(colonFps) && colonFps > 0 && colonFps <= 240 && /^\d+(\.\d+)?$/.test(String(colon[0]))) {
            this.targetFps = colonFps;
            this.forcedFps = colonFps;
          }
        }

        if (fps && typeof fps === "function") {
          fps(this.targetFps);
          if (!getPackMode()) {
            log.lisp.debug(`Default FPS set to: ${this.targetFps}${this.forcedFps ? " (forced)" : ""}`);
          }
        }

        // ...existing boot code...

        this.globalDef.paramA = params[0];
        this.globalDef.paramB = params[1];
        this.globalDef.paramC = params[2];

        // Initialize microphone reference but don't auto-connect
        if (sound?.microphone) {
          this.microphoneApi = sound.microphone;

          // Only auto-connect if the piece actually uses microphone functions
          const usesMicrophone = this.containsMicrophoneFunctions(this.ast);

          if (
            usesMicrophone &&
            this.microphoneApi.permission === "granted" &&
            sound.enabled?.()
          ) {
            console.log(
              "🎤 Boot: Auto-connecting microphone (piece uses mic functions)",
            );
            delay(() => {
              this.microphoneApi.connect();
            }, 15);
          } else if (usesMicrophone) {
            console.log(
              "🎤 Boot: Piece uses microphone but permission not granted or sound disabled",
            );
          }
        } else {
          // console.log("🎤 Boot: No microphone API available");
        }

        // Just set up initial state, don't execute program here
        // console.log(pieceCount);

        // Detect first-line color from AST if not already set (e.g., during resize)
        if (!this.firstLineColor && this.ast) {
          this.detectFirstLineColor();
        }

        // 🧹 Mark that we need to wipe the screen on first paint
        this.needsInitialWipe = true;
        
        // 🧹 Clear screen on initial boot to remove previous piece's content
        // Use first-line color as background, or erase to transparent
        if (this.firstLineColor) {
          wipe(this.firstLineColor);
        } else {
          wipe("erase");
        }

        // Set initial ink color to undefined for KidLisp pieces
        // This ensures a clean slate for each piece instead of inheriting system colors
        // Always reset on boot to prevent carrying over system/previous ink state
        this.inkState = undefined;
        this.inkStateSet = false;
        return emojiReady;
      },
      paint: ($) => {
        if (emojiReady) return;
        this.richFlowActive = false;
        // 🔄 GPU failover reset — if an effect just got disabled, restart the
        // piece so feedback loops (burn) don't carry corrupted frames.
        if (typeof self !== "undefined" && self.__gpuFailoverOccurred) {
          self.__gpuFailoverOccurred = false;
          this.frameCount = 0;
          this.needsInitialWipe = true;
          console.log("🎮 GPU failover detected — resetting piece for clean feedback loop");
        }

        // 🎯 Start performance frame tracking
        this.startFrame();

        // console.log("🖌️ Kid Lisp is Painting...", $.paintCount);
        // 🕐 Timing updates moved to sim() for consistent framerate

        // Cache kidlisp source for QR code generation instantly
        // This prevents caching work-in-progress code and saves server space
        // BUT: Skip caching in embedded contexts to prevent interference
        const cacheDelayFrames = 0; // Instant caching

        if (!this.isEmbeddedContext &&
          this.frameCount >= cacheDelayFrames && !this.cachedCode && !this.cacheInitiated) {
          this.cacheInitiated = true; // Only kick off caching once per module load
          
          // Debug: Log that we're about to cache this source
          if ($.kidlispCreateCode) {
            console.log('🎨 paint() triggering cache for NEW code:', {
              sourceLength: source.length,
              sourcePreview: source.substring(0, 100)
            });
          }
          
          this.cacheKidlispSource(source, $);
        }

        // Clear syntax signals from previous frame
        this.clearSyntaxSignals();

        // Update HUD with syntax highlighting
        this.updateHUDWithSyntaxHighlighting($);

        // 🔄 FRAME-LEVEL RESET: Reset evaluation counters and clear frame cache
        if (this.perf.enabled) {
          this.perf.evalCallCount = 0;
          this.perf.bodyProcessCount = 0;
          // Clear frame-level expression cache for new frame
          if (this.frameCache) {
            this.frameCache.clear();
          }
        }

        // Restore KidLisp ink state at the beginning of each paint frame
        // This ensures ink color persists despite modifications by HUD, QR codes, etc.
        if (this.inkStateSet && this.inkState !== undefined) {
          $.ink?.(this.inkState);
        } else {
          // If no ink has been explicitly set in KidLisp, set ink to undefined
          // This prevents inheriting colors from HUD, QR codes, etc. and allows
          // the underlying system to handle the undefined ink state properly
          $.ink?.(undefined);
        }

        perfStart("frame-evaluation");
        try {
          // Set up command queue to defer final drawing commands
          this.postEmbedCommands = [];
          this.postCompositeCommands = []; // 🎯 Reset post-composite commands at frame start
          this.inEmbedPhase = false;

          // Scan for $codes and pre-mark them as loading for syntax highlighting
          this.scanAndMarkEmbeddedCodes(source);

          // 🔍 TOTAL FRAME TIMING: Start measuring complete execution cycle
          const totalFrameStart = performance.now();

          // Performance mode: disable logging when FPS is low
          if (!this.performanceMode) this.performanceMode = { enabled: false, lastCheck: 0 };
          if (performance.now() - this.performanceMode.lastCheck > 1000) {
            // Check FPS every second
            const fps = $.system?.fps || 60;
            this.performanceMode.enabled = fps < 30;
            this.performanceMode.lastCheck = performance.now();
            if (this.performanceMode.enabled) {
              // console.log("🚀 PERFORMANCE MODE: Enabled due to low FPS:", fps);
            }
          }

          // Clear frame cache for new frame
          this.frameCache = new Map();

          // Execute the full program first (draws current content and creates embedded layers)
          this.localEnvLevel = 0; // Reset state per program evaluation.
          this.localEnv = this.localEnvStore[this.localEnvLevel];

          const mainEvalStart = performance.now();

          // Save the ORIGINAL display buffer at the start of each frame
          // This is the buffer we need to restore to after drawing to layer0/bake buffers
          // We create a stable buffer object that won't be mutated by page() calls
          const displayPixels = $.screen.pixels;  // Save the actual pixels reference
          const screen = {
            width: $.screen.width,
            height: $.screen.height,
            pixels: displayPixels
          };

          // Store for later use in compositing
          this.displayBuffer = screen;
          
          // 🧹 Clear screen on first paint frame to remove previous piece's content
          if (this.needsInitialWipe) {
            if (this.firstLineColor) {
              $.wipe(this.firstLineColor);
            } else {
              // Clear to transparent by directly filling the pixel buffer
              if (screen && screen.pixels) {
                screen.pixels.fill(0);
              }
            }
            this.needsInitialWipe = false;
          }
          
          //  LAYER 0: Create or reuse layer 0 for all pre-bake drawing
          // This ensures KidLisp never draws directly to screen, preventing scroll issues
          if (this.layer0Fresh) this.layer0 = null, (this.layer0Fresh = false);
          if (!this.layer0) {
            this.layer0 = {
              width: screen.width,
              height: screen.height,
              pixels: new Uint8ClampedArray(screen.width * screen.height * 4)
            };
            // Initialize new layer0 with first-line color (first-word principle)
            if (this.firstLineColor) {
              // Manually fill the buffer with the color instead of using wipe
              // to avoid bounds errors before proper API setup
              const color = this.resolveColorToRGBA(this.firstLineColor, $);
              if (color) {
                const pixels = this.layer0.pixels;
                for (let i = 0; i < pixels.length; i += 4) {
                  pixels[i] = color[0];     // R
                  pixels[i + 1] = color[1]; // G
                  pixels[i + 2] = color[2]; // B
                  pixels[i + 3] = color[3] !== undefined ? color[3] : 255; // A
                }
                // console.log(`🎨 Initialized new layer0 with first-line color:`, this.firstLineColor);
              }
              // Flag: run a proper $.wipe on layer0 after $.page switch below.
              // resolveColorToRGBA doesn't handle fade:/p0/p1/rainbow/zebra — the real
              // kidlisp wipe does, and it bakes the first-word color into layer0 so
              // it's not stranded on the screen/back buffer during compositing.
              this.layer0NeedsFirstLineWipe = true;
            }
          } else if (this.layer0.width !== screen.width || this.layer0.height !== screen.height) {
            // Resize layer 0 if screen dimensions changed
            const oldPixels = this.layer0.pixels;
            const oldWidth = this.layer0.width;
            const oldHeight = this.layer0.height;
            
            this.layer0.width = screen.width;
            this.layer0.height = screen.height;
            this.layer0.pixels = new Uint8ClampedArray(screen.width * screen.height * 4);
            
            // Fill resized layer0 with first-line color before copying old content
            if (this.firstLineColor) {
              const color = this.resolveColorToRGBA(this.firstLineColor, $);
              if (color) {
                const pixels = this.layer0.pixels;
                for (let i = 0; i < pixels.length; i += 4) {
                  pixels[i] = color[0];     // R
                  pixels[i + 1] = color[1]; // G
                  pixels[i + 2] = color[2]; // B
                  pixels[i + 3] = color[3] !== undefined ? color[3] : 255; // A
                }
                // console.log(`🎨 Resized layer0, filled with first-line color:`, this.firstLineColor);
              }
              // NOTE: deliberately NOT setting layer0NeedsFirstLineWipe here —
              // the resize path copies old pixels on top of the fill below, and a
              // full $.wipe after $.page would destroy that accumulated content.
              // The manual RGBA fill above is sufficient for the newly-exposed area.
            }

            // Copy old content on top of the background color
            if (oldPixels && oldPixels.length > 0 && !(oldPixels.buffer && oldPixels.buffer.detached)) {
              const copyWidth = Math.min(oldWidth, screen.width);
              const copyHeight = Math.min(oldHeight, screen.height);
              
              for (let y = 0; y < copyHeight; y++) {
                const srcOffset = y * oldWidth * 4;
                const destOffset = y * screen.width * 4;
                const rowLength = copyWidth * 4;
                
                if (srcOffset + rowLength <= oldPixels.length && 
                    destOffset + rowLength <= this.layer0.pixels.length) {
                  this.layer0.pixels.set(oldPixels.subarray(srcOffset, srcOffset + rowLength), destOffset);
                }
              }
            }
          }
          
          // 🎨 Layer0 persists across frames for accumulation effects
          // DON'T copy screen to layer0 - layer0 maintains its own state
          
          // 🎨 Clear screen every frame before compositing layers
          // This ensures proper alpha compositing: layer0 content replaces screen
          // rather than blending with previous frame's screen content
          if (screen && screen.pixels) {
            // 🎯 Clear any stale mask from previous frame before wiping screen
            // Without this, the wipe only clears the masked region, leaving
            // stale content in unmasked areas (e.g., left half of $faim)
            $.unmask();

            // DEBUG: Check what we're about to clear
            if (this.bakes && this.bakes[0]) {
              const aboutToClearBake = screen.pixels === this.bakes[0].pixels;
              // console.log(`🧹 ABOUT TO CLEAR: screen.pixels === bake[0]? ${aboutToClearBake}`);
              // if (aboutToClearBake) {
                // console.error("❌ ERROR: About to clear BAKE BUFFER instead of display!");
              // }
            }

            if (this.firstLineColor) {
              // Fill with first-line color as background
              $.wipe(this.firstLineColor);
            } else {
              // Clear to transparent for normal operation
              screen.pixels.fill(0);
            }
          }
          
          // Reset bake index before evaluation (starts at -1 = drawing to layer 0)
          if (this.bakes) {
            this.currentBakeIndex = -1;
            
            // 🔄 RESIZE CHECK: Force resize all bake layers if screen dimensions changed
            // This prevents dimension mismatches during rapid window resizing
            for (let i = 0; i < this.bakes.length; i++) {
              const bakeLayer = this.bakes[i];
              if (bakeLayer && (bakeLayer.width !== screen.width || bakeLayer.height !== screen.height)) {
                // console.log(`🔄 Force resizing bake layer ${i} from ${bakeLayer.width}x${bakeLayer.height} to ${screen.width}x${screen.height}`);
                const oldPixels = bakeLayer.pixels;
                const oldWidth = bakeLayer.width;
                const oldHeight = bakeLayer.height;
                
                // Create new buffer with screen dimensions
                const newPixels = new Uint8ClampedArray(screen.width * screen.height * 4);
                newPixels.fill(0); // Transparent
                
                // Copy old content
                if (oldPixels && oldPixels.length > 0 && !(oldPixels.buffer && oldPixels.buffer.detached)) {
                  const copyWidth = Math.min(oldWidth, screen.width);
                  const copyHeight = Math.min(oldHeight, screen.height);
                  
                  for (let y = 0; y < copyHeight; y++) {
                    const srcOffset = y * oldWidth * 4;
                    const destOffset = y * screen.width * 4;
                    const rowLength = copyWidth * 4;
                    
                    if (srcOffset + rowLength <= oldPixels.length && 
                        destOffset + rowLength <= newPixels.length) {
                      newPixels.set(oldPixels.subarray(srcOffset, srcOffset + rowLength), destOffset);
                    }
                  }
                }
                
                // Update the layer
                bakeLayer.width = screen.width;
                bakeLayer.height = screen.height;
                bakeLayer.pixels = newPixels;
                bakeLayer.burned = false; // Unmark as burned after resize
              }
            }
          }
          
          // 🔥 CRITICAL: Clear burned buffer at start of frame
          // This ensures burn only takes effect when explicitly called each frame
          // Without this, burnedBuffer persists and causes stale compositing
          this.burnedBuffer = null;
          
          // 🎨 CRITICAL FIX: Layer0 should PERSIST across frames for accumulation effects
          // Only clear layer0 if EXPLICITLY requested (e.g., when wipe is called without firstLineColor)
          // This allows drawing commands like 'purple, ink red, line' to accumulate across frames
          // The screen buffer is cleared separately (below) to ensure proper compositing
          // DO NOT clear layer0 automatically - it maintains its own persistent state
          
          // Reset persistence flag for the next frame
          // It must be re-triggered by a transform call in this frame
          this.preserveLayer0NextFrame = false;
          
          // Switch to layer 0 as initial drawing target
          $.page(this.layer0);

          // 🚨 CRITICAL FIX: Manually update $.screen to point to layer0
          if (!$.screen) {
            $.screen = { width: this.layer0.width, height: this.layer0.height, pixels: this.layer0.pixels };
          } else {
            $.screen.width = this.layer0.width;
            $.screen.height = this.layer0.height;
            $.screen.pixels = this.layer0.pixels;
          }

          // 🎨 First-word color: bake into layer0 once per creation/resize, using the
          // real kidlisp wipe (handles fade:/p0/p1/rainbow/zebra — resolveColorToRGBA
          // above only covers plain color names/RGB). Without this, the first-word
          // color sits on the screen buffer and layer0 stays transparent, causing the
          // color to live on the back/display buffer instead of being baked in.
          if (this.layer0NeedsFirstLineWipe && this.firstLineColor) {
            try {
              $.wipe(this.firstLineColor);
            } catch (err) {
              // If wipe somehow fails (early boot edge cases), the manual RGBA fill
              // above is a best-effort fallback for simple colors.
              console.warn("⚠️ layer0 first-line wipe failed:", err?.message);
            }
            // Set reframe background to the first-word color so resize fills correctly.
            if ($.backgroundFill) {
              try { $.backgroundFill(this.firstLineColor); } catch (_) {}
            }
            this.layer0NeedsFirstLineWipe = false;
          }

          // Evaluate the entire AST - bake() calls will switch to bake buffers
          if (this.compiled && this.gpuFrame) $.gpuFrame?.probe?.();
          this.gpuActive = !!(this.compiled && this.gpuFrame && $.gpuFrame?.available);
          if (this.gpuActive) this.gpuFrame.reset();
          /*const evaluated = */ withKidlispConsoleCapture(() => (this.compiled ? this.compiled.run($) : this.evaluate(this.ast, $, undefined, undefined, true)));
          if (this.gpuActive && this.gpuFrame.ops) { let meshes = null; if (this.gpuFrame.meshVersion !== this.gpuFrameMeshesSent) { this.gpuFrameMeshesSent = this.gpuFrame.meshVersion; meshes = [...this.gpuFrame.meshes.values()].map((m) => ({ id: m.id, verts: m.verts.slice(), faces: m.faces.slice() })); } $.gpuFrame.send(this.gpuFrame.take(), this.gpuFrame.overlay, meshes); }
          
          // 🍞 IMPLICIT TRAILING BAKE: If we used bake and ended on a bake buffer,
          // automatically create one more empty bake buffer to finalize the current one.
          // This makes the last bake buffer eligible for compositing without requiring
          // an explicit trailing bake in the syntax.
          if (this.currentBakeIndex >= 0 && this.bakes) {
            // console.log(`🍞 AUTO-FINALIZING: Adding implicit trailing bake to finalize buffer ${this.currentBakeIndex}`);
            const currentPixels = this.bakes[this.currentBakeIndex] ? 
              Array.from(this.bakes[this.currentBakeIndex].pixels).filter((_, i) => i % 4 === 3 && this.bakes[this.currentBakeIndex].pixels[i] > 0).length : 0;
            // console.log(`🍞 AUTO-FINALIZING: Current buffer ${this.currentBakeIndex} has ${currentPixels} pixels before implicit bake`);
            
            // Call bake to create a new empty buffer
            // Increment to next bake layer
            this.currentBakeIndex++;
            // console.log(`🍞 AUTO-BAKE: Switching to bake buffer ${this.currentBakeIndex}`);
            
            // Get current screen dimensions
            const width = $.screen?.width || 256;
            const height = $.screen?.height || 256;
            
            // Create new empty bake buffer
            const bakeBuffer = {
              width: width,
              height: height,
              pixels: new Uint8ClampedArray(width * height * 4)
            };
            
            // Initialize as transparent
            bakeBuffer.pixels.fill(0);
            
            // Store in bakes array
            this.bakes[this.currentBakeIndex] = bakeBuffer;
            
            // Don't alias screen.pixels - just mark the buffer as active
            this.activeBakeBuffer = bakeBuffer;
            
            // console.log(`🍞 AUTO-FINALIZING: After implicit bake, currentBakeIndex=${this.currentBakeIndex}, total buffers=${this.bakes?.length}`);
          }
          
          if (VERBOSE) console.log("🎬 Finished evaluation");
          const mainEvalTime = performance.now() - mainEvalStart;

          // Mark that we're now in the embed rendering phase
          this.inEmbedPhase = true;

          // Update embedded layers (evaluate their code and update buffers)
          // But DON'T paste them yet - we'll composite them in the right order below
          const embedStart = performance.now();
          // Save current drawing target before rendering embedded layers
          // We need to create a stable buffer object because $.screen gets mutated by page()
          const screenBeforeEmbeds = {
            width: $.screen.width,
            height: $.screen.height,
            pixels: $.screen.pixels  // Save the actual buffer reference
          };
          // Update embedded layer buffers without pasting
          if (this.embeddedLayers && this.embeddedLayers.length > 0) {
            const frameValue = $.frame || this.frameCount || 0;

            this.embeddedLayers.forEach((embeddedLayer, index) => {
              // Skip layers already evaluated this frame by updateEmbeddedLayer()
              // (called from embed() during main AST evaluate above).
              // Without this guard, each embedded layer runs twice per frame.
              if (embeddedLayer.lastFrameEvaluated === frameValue) return;
              const shouldEvaluate = this.shouldLayerExecuteThisFrame($, embeddedLayer);
              this.renderSingleLayer($, embeddedLayer, frameValue, shouldEvaluate);
            });
          }
          // Restore drawing target after embedded layers (could be layer0 or a bake layer)
          $.page(screenBeforeEmbeds);
          
          // 🚨 CRITICAL FIX: Manually update $.screen to point to screenBeforeEmbeds
          $.screen.width = screenBeforeEmbeds.width;
          $.screen.height = screenBeforeEmbeds.height;
          $.screen.pixels = screenBeforeEmbeds.pixels;
          
          const embedTime = performance.now() - embedStart;


          // 🔍 TOTAL FRAME TIMING: Disabled for cleaner console
          const totalFrameTime = performance.now() - totalFrameStart;
          // if (totalFrameTime > 10) { // Only log very slow frames
          //   console.log(`🔍 TOTAL FRAME: ${totalFrameTime.toFixed(2)}ms | main=${mainEvalTime.toFixed(2)}ms, embed=${embedTime.toFixed(2)}ms`);
          // }

          // Finally execute any drawing commands that should be on top
          this.inEmbedPhase = false;

          // Execute accumulated post-embed commands
          this.postEmbedCommands.forEach((cmd, i) => {
            try {
              cmd.func(...cmd.args);
            } catch (err) {
              console.error(`Error executing post-embed command ${cmd.name}:`, err);
            }
          });
          this.postEmbedCommands = [];

          // � CRITICAL: Restore original screen before compositing
          // During evaluation, $.screen may have been switched to layer0 or bake buffers
          // We need to composite all layers onto the ORIGINAL screen buffer
          $.page(screen);

          // 🎯 Clear mask before compositing to ensure full layer0 is pasted
          // Without this, the mask from the last KidLisp mask() call clips
          // the layer0 paste, hiding content outside the masked region
          $.unmask();

          // 🧽 Clear erase target before compositing
          if ($.setEraseTarget) $.setEraseTarget(null, 0);

          // 🚨 CRITICAL FIX: Manually update $.screen to point to the display screen
          $.screen.width = screen.width;
          $.screen.height = screen.height;
          $.screen.pixels = screen.pixels;

          // 🍞 COMPOSITE: Proper layering order
          // If burn was called: just use the burned buffer (which already has everything composited)
          // Otherwise: layer0 → embedded layers → bake buffers
          
          const hasBurnedBuffer = this.burnedBuffer && this.burnedBuffer.pixels;

          if (hasBurnedBuffer) {
            // 🚀 FAST PATH: Burn was called - single paste of pre-composited buffer
            // Check dimensions match before pasting to avoid bounds errors
            if (this.burnedBuffer.width === screen.width && this.burnedBuffer.height === screen.height) {
              try {
                $.paste(this.burnedBuffer, 0, 0, 1, true); // true = blit mode, direct copy
              } catch (error) {
                console.warn(`⚠️ Error pasting burnedBuffer:`, error.message);
              }
            } else {
              console.warn(`⚠️ Skipping burnedBuffer paste due to dimension mismatch: burned=${this.burnedBuffer.width}x${this.burnedBuffer.height}, screen=${screen.width}x${screen.height}`);
            }
            
            // 🎯 FIX: Also paste embedded layers on top of burned buffer
            // 🚀 GPU OPTIMIZATION: Batch all embedded layers for single GPU composite pass
            if (this.embeddedLayers && this.embeddedLayers.length > 0) {
              const layersForComposite = [];
              for (let i = 0, len = this.embeddedLayers.length; i < len; i++) {
                const embeddedLayer = this.embeddedLayers[i];
                if (embeddedLayer.buffer && embeddedLayer.buffer.pixels) {
                  layersForComposite.push({
                    pixels: embeddedLayer.buffer.pixels,
                    width: embeddedLayer.buffer.width,
                    height: embeddedLayer.buffer.height,
                    x: typeof embeddedLayer.x === "number" ? Math.round(embeddedLayer.x) : 0,
                    y: typeof embeddedLayer.y === "number" ? Math.round(embeddedLayer.y) : 0,
                    alpha: typeof embeddedLayer.alpha === "number" ? embeddedLayer.alpha : 255
                  });
                }
              }
              
              if (layersForComposite.length > 0 && $.compositeLayers) {
                try {
                  $.compositeLayers(layersForComposite);
                } catch (error) {
                  console.warn(`⚠️ Error in batch composite (burn path), falling back:`, error.message);
                  for (let i = 0; i < layersForComposite.length; i++) {
                    const layer = layersForComposite[i];
                    this.pasteWithAlpha($, { pixels: layer.pixels, width: layer.width, height: layer.height }, layer.x, layer.y, layer.alpha);
                  }
                }
              } else if (layersForComposite.length > 0) {
                for (let i = 0; i < layersForComposite.length; i++) {
                  const layer = layersForComposite[i];
                  try {
                    this.pasteWithAlpha($, { pixels: layer.pixels, width: layer.width, height: layer.height }, layer.x, layer.y, layer.alpha);
                  } catch (error) {
                    console.warn(`⚠️ Error pasting embedded layer ${i} (burn path):`, error.message, error.stack);
                  }
                }
              }
            }
          } else {
            // 🐌 SLOW PATH: No burn - composite all layers individually

            // Step 1: Paste layer 0 (all drawing before first bake, or all drawing if no bake)
            // Always paste layer0 to ensure thin lines are rendered (optimization removed due to false negatives)
            // 🎯 FIX: Use pasteWithAlpha with alpha=255 instead of $.paste to handle overlapping embedded layers at (0,0)
            if (this.layer0 && this.layer0.pixels) {
              // Check dimensions match before pasting to avoid bounds errors
              if (this.layer0.width === screen.width && this.layer0.height === screen.height) {

                // 📊 Diagnostic: check layer0 has pixel data before compositing
                if (globalThis.AC_KL_ENV_TRACE === true && this.frameCount % 8 === 0 && this.frameCount <= 64) {
                  let nonZero = 0;
                  const l0 = this.layer0.pixels;
                  const step = Math.max(1, (l0.length / 200) | 0);
                  for (let i = 0; i < l0.length; i += step) { if (l0[i] !== 0) nonZero++; }
                  const screenNZ = (() => {
                    let nz = 0;
                    const sp = screen.pixels;
                    const st = Math.max(1, (sp.length / 200) | 0);
                    for (let i = 0; i < sp.length; i += st) { if (sp[i] !== 0) nz++; }
                    return nz;
                  })();
                  console.log(`🎨 [f${this.frameCount}] layer0: ${this.layer0.width}x${this.layer0.height} nonZero=${nonZero}/200 | screen: ${screen.width}x${screen.height} nonZero=${screenNZ}/200 | embeds=${this.embeddedLayers?.length || 0} bakes=${this.bakes?.length || 0}`);
                }

                try {
                  // Use pasteWithAlpha instead of $.paste - this respects alpha channel in layer0
                  // and prevents it from overwriting transparent pixels in embedded layers at (0,0)
                  this.pasteWithAlpha($, this.layer0, 0, 0, 255, false);
                } catch (error) {
                  console.warn(`⚠️ Error pasting layer0:`, error.message);
                }
              } else {
                console.warn(`⚠️ Skipping layer0 paste due to dimension mismatch: layer0=${this.layer0.width}x${this.layer0.height}, screen=${screen.width}x${screen.height}`);
              }
            }
            // Note: We don't wipe the screen here anymore - that happens before embedded layers render
            
            // Step 2: Paste all bake buffers on top of layer0
            // 🚀 OPTIMIZATION: Traditional for loop is faster than forEach
            if (this.bakes) {
              for (let i = 0, len = this.bakes.length; i < len; i++) {
                const bakeLayer = this.bakes[i];
                // Skip layers marked as "burned" (they've been composited into the burned buffer)
                if (bakeLayer && bakeLayer.pixels && !bakeLayer.burned) {
                  // Check dimensions match before pasting to avoid bounds errors
                  if (bakeLayer.width === screen.width && bakeLayer.height === screen.height) {
                    try {
                      $.paste(bakeLayer, 0, 0);
                    } catch (error) {
                      console.warn(`⚠️ Error pasting bake layer ${i}:`, error.message);
                    }
                    // 🧽 Apply eraseMask: punch through all composited layers below
                    if (bakeLayer.eraseMask) {
                      const dst = screen.pixels;
                      const mask = bakeLayer.eraseMask;
                      const totalPixels = bakeLayer.width * bakeLayer.height;
                      for (let p = 0; p < totalPixels; p++) {
                        if (mask[p] > 0) {
                          const di = p * 4;
                          const normalAlpha = 1 - mask[p] / 255;
                          dst[di + 3] = (dst[di + 3] * normalAlpha + 0.5) | 0;
                          if (dst[di + 3] === 0) {
                            dst[di] = 32;
                            dst[di + 1] = 32;
                            dst[di + 2] = 32;
                          }
                        }
                      }
                    }
                  } else {
                    console.warn(`⚠️ Skipping bake layer ${i} paste due to dimension mismatch: bake=${bakeLayer.width}x${bakeLayer.height}, screen=${screen.width}x${screen.height}`);
                  }
                }
              }
            }

            // Step 3: Paste embedded layers last so they sit above everything
            // 🚀 GPU OPTIMIZATION: Batch all embedded layers for single GPU composite pass
            if (this.embeddedLayers && this.embeddedLayers.length > 0) {
              // Build layer array for GPU compositing
              const layersForComposite = [];
              for (let i = 0, len = this.embeddedLayers.length; i < len; i++) {
                const embeddedLayer = this.embeddedLayers[i];
                if (embeddedLayer.buffer && embeddedLayer.buffer.pixels) {
                  layersForComposite.push({
                    pixels: embeddedLayer.buffer.pixels,
                    width: embeddedLayer.buffer.width,
                    height: embeddedLayer.buffer.height,
                    x: typeof embeddedLayer.x === "number" ? Math.round(embeddedLayer.x) : 0,
                    y: typeof embeddedLayer.y === "number" ? Math.round(embeddedLayer.y) : 0,
                    alpha: typeof embeddedLayer.alpha === "number" ? embeddedLayer.alpha : 255
                  });
                }
              }
              
              // Try GPU batch composite (falls back to CPU internally if unavailable)
              if (layersForComposite.length > 0 && $.compositeLayers) {
                try {
                  $.compositeLayers(layersForComposite);
                } catch (error) {
                  console.warn(`⚠️ Error in batch composite, falling back to individual pastes:`, error.message);
                  // Fallback: paste each layer individually
                  for (let i = 0; i < layersForComposite.length; i++) {
                    const layer = layersForComposite[i];
                    this.pasteWithAlpha($, { pixels: layer.pixels, width: layer.width, height: layer.height }, layer.x, layer.y, layer.alpha);
                  }
                }
              } else if (layersForComposite.length > 0) {
                // No compositeLayers available, use individual pastes
                for (let i = 0; i < layersForComposite.length; i++) {
                  const layer = layersForComposite[i];
                  try {
                    this.pasteWithAlpha($, { pixels: layer.pixels, width: layer.width, height: layer.height }, layer.x, layer.y, layer.alpha);
                  } catch (error) {
                    console.warn(`⚠️ Error pasting embedded layer ${i}:`, error.message, error.stack);
                  }
                }
              }
            }
          }

          // 🎯 STEP 4: Execute post-composite commands (zoom/scroll/contrast that should affect entire composite)
          // These run AFTER embedded layers are composited, so they affect the full result
          // 🚀 GPU OPTIMIZATION: Batch compatible effects (zoom/scroll/contrast/brightness) into ONE GPU pass
          if (this.postCompositeCommands && this.postCompositeCommands.length > 0) {
            // 📊 Diagnostic: log which post-composite commands run
            if (this.frameCount % 8 === 0 && this.frameCount <= 64) {
              console.log(`🎨 [f${this.frameCount}] post-composite: [${this.postCompositeCommands.map(c => c.name).join(', ')}]`);
            }
            // Execute each post-composite command directly via its captured closure
            // This ensures zoom/scroll/etc. operate on the composited screen buffer
            for (const cmd of this.postCompositeCommands) {
              try {
                cmd.func();
              } catch (err) {
                console.error(`Error executing post-composite command ${cmd.name}:`, err);
              }
            }
            this.postCompositeCommands = [];
          }

          // 🎯 Render performance HUD overlay (always rendered last)
          if (this.perf.showHUD) {
            this.renderPerformanceHUD($);
          }

          // 🎤 Sung clock tracks show their glyphs, lit as they are heard.
          this.paintSingAlong($);

        } catch (err) {
          console.error("⛔ Evaluation failure:", err);
        }
        perfEnd("frame-evaluation");

        // Display performance logs in the piece
        if (PERF_LOG && perfLogs.length > 0) {
          $.ink?.("yellow");
          perfLogs.forEach((log, index) => {
            $.write?.(log, { x: 2, y: 24 + index * 12 }, "black");
          });
        }

        // TODO: Re-enable the below:
        // Print the program output value in the center of the screen if
        // necessary.
        // ink("white").write(evaluated || "nada", { center: "xy" });

        // QR code is now handled as an overlay in disk.mjs

        // TODO: Add haltability to paint with a shortcut that triggers the below.
        // return false;

        // 🎯 CRITICAL: Restore to display buffer at end of frame
        // This ensures the NEXT frame starts with $.screen.pixels pointing to the display buffer,
        // not to layer0 or a bake buffer!
        $.page(this.displayBuffer);

        // 🚨 CRITICAL FIX: Manually update $.screen to point to the display buffer
        $.screen.width = this.displayBuffer.width;
        $.screen.height = this.displayBuffer.height;
        $.screen.pixels = this.displayBuffer.pixels;

        // 🚨 Display validation errors at bottom of screen (skip in embed/projection/keep-bundle mode)
        const isProjectionMode = (typeof location !== 'undefined' && location.search?.indexOf('nolabel') > -1) || (typeof window !== 'undefined' && !!window.acKEEP_MODE);
        if (this.lastValidationErrors && this.lastValidationErrors.length > 0 && !isProjectionMode) {
          const errorText = `❌ ${this.lastValidationErrors.join(', ')}`;
          const textY = $.screen.height - 10; // 10 pixels from bottom
          // Draw error text in red using MatrixChunky8 font
          $.ink("red").write(errorText, { x: 2, y: textY }, undefined, undefined, false, "MatrixChunky8");
        }

        // 🎬 Signal first frame to kidlisp.com (always, regardless of trace settings)
        if (this.frameCount === 1) {
          postToParent({ type: 'kidlisp-first-frame', timestamp: performance.now() });
        }

        // 🔍 Post execution trace on first frame for kidlisp.com visualization
        if (isKidlispTraceEnabled() && this.frameCount === 1) {
          postExecutionTrace();
        }

        // 🎯 End performance frame tracking
        this.endFrame();
      },
      sim: (api) => {
        const { sound } = api;
        // 🕐 Handle timing updates in sim (runs at consistent 120fps)
        this.frameCount++; // Increment frame counter for timing functions
        resetRainbowCache(); // Reset rainbow cache for new frame to ensure color cycling

        // Poll speaker for audio amplitude data (like clock.mjs does)
        sound.speaker?.poll();

        // Make sure we have microphone reference (could come from sound parameter)
        if (!this.microphoneApi && sound?.microphone) {
          this.microphoneApi = sound.microphone;
        }

        // Always poll microphone if available (like stample does)
        if (this.microphoneApi) {
          this.microphoneApi.poll?.();

          // Update connection status
          if (this.microphoneApi.connected && !this.microphoneConnected) {
            this.microphoneConnected = true;
            console.log("🎤 Microphone connected in kidlisp");
          }
          
          // 🎤 Update mic global variable
          if (this.microphoneApi.connected) {
            // Use real microphone amplitude when connected
            this.globalDef.mic = this.microphoneApi.amplitude || 0;
          } else {
            // Fun default animation when not connected
            this.globalDef.mic = this.getMicDefaultValue();
          }
        } else {
          // No microphone API available - use fun default
          this.globalDef.mic = this.getMicDefaultValue();
        }
        
        // � Poll audio data directly from window for lowest latency
        // (bypasses worker message queue - updated by boot.mjs on postMessage)
        if (typeof window !== 'undefined' && window.__acAudioData) {
          const ad = window.__acAudioData;
          this.updateAudioGlobals({
            ...ad,
            __source: "module:window",
          });
        }
        
        // �🎤 DEBUG: Log mic value occasionally
        // if (this.frameCount % 120 === 0) {
        //   console.log("🎤 Mic global:", {
        //     value: this.globalDef.mic.toFixed(3),
        //     connected: this.microphoneConnected,
        //     hasApi: !!this.microphoneApi,
        //     mode: this.microphoneConnected ? "live" : this.micDefaultMode
        //   });
        // }

        // Debug: Log mic data occasionally
        if (this.frameCount % 60 === 0 && this.microphoneApi?.connected) {
          console.log("🎤 Mic amplitude:", this.microphoneApi.amplitude);
        }

        // Update melody playback
        this.updateMelodies(api);
      },
      act: ({ event: e, api }) => {
        if (this.richFlowActive && this.richFlow?.act(e, api)) return;
        // 👆 The hand, tracked every event. `down` is the state a button needs and
        // KidLisp never had: it could see a press and never a release, so you could
        // say "on tap, do X" but not "while held, be red." Now you can.
        // With a resolution of its own, the hand is read in the piece's pixels.
        const at = e.x === undefined ? null : (api?.res?.point?.(e.x, e.y) ?? e);
        if (e.is("touch")) {
          this.globalDef.down = 1;
          this.globalDef.penx = at?.x ?? 0;
          this.globalDef.peny = at?.y ?? 0;
        }
        if (e.is("draw")) {
          this.globalDef.penx = at?.x ?? this.globalDef.penx;
          this.globalDef.peny = at?.y ?? this.globalDef.peny;
        }
        if (e.is("lift")) {
          this.globalDef.down = 0;
          api.needsPaint();
          if (this.lifter)
            withKidlispConsoleCapture(() => this.evaluate(this.lifter, api));
        }
        // Keys and the pad are state read on the frame by `key` and `pad`,
        // never callbacks: a plan can carry a boolean, not a closure.
        if (e.is("keyboard:down") || e.is("keyboard:up")) {
          const k = String(e.key ?? e.name?.split(":")[2] ?? "").toLowerCase();
          const name = k === " " ? "space" : k;
          if (e.is("keyboard:down")) this.keysDown.add(name); else this.keysDown.delete(name);
          api.needsPaint();
        }
        if (e.is("gamepad")) {
          if (typeof e.axis === "number") this.padState[["leftx", "lefty", "rightx", "righty"][e.axis] || "axis" + e.axis] = Number(e.value) || 0;
          if (typeof e.button === "number") this.padState[({0: "a", 1: "b", 2: "x", 3: "y", 4: "lb", 5: "rb", 6: "lt", 7: "rt", 8: "back", 9: "start", 10: "ls", 11: "rs", 12: "up", 13: "down", 14: "left", 15: "right"})[e.button] || "button" + e.button] = e.action === "push" ? 1 : 0;
          api.needsPaint();
        }

        // Check for center tap to hide UI (only if no custom tap/draw handlers)
        if (e.is("touch")) {
          // console.log("🫵 Touch event detected in kidlisp piece");

          const hasTapHandler = this.tapper !== null;
          const hasDrawHandler = this.drawer !== null;

          // console.log("🔍 Handler check:", { 
          //   hasTapHandler, 
          //   hasDrawHandler,
          //   tapper: this.tapper,
          //   drawer: this.drawer
          // });

          // If piece has custom interaction handlers, use them normally
          if (hasTapHandler || hasDrawHandler) {
            // console.log("📝 Using custom handlers");
            api.needsPaint();
            if (hasTapHandler) this.tap(api);
          } else {
            // No custom handlers - any tap toggles HUD (but not in pack mode)
            // console.log("🎯 No custom handlers, toggling HUD for any tap");
            if (!getPackMode()) {
              // Skip sound only for embedded/inline KidLisp (kidlisp.com editor, PJ KidLisp)
              // .lisp file pieces keep the sound
              const skipSound = !this.isLispFile;
              api.toggleHUD(false, skipSound);
            }
          }
        }

        if (e.is("draw")) {
          const hasDrawHandler = this.drawer !== null;
          if (hasDrawHandler) {
            api.needsPaint();
            this.draw(api, { dy: e.delta.y, dx: e.delta.x });
          }
        }

        // Handle microphone connection events
        if (e.is("microphone-connect:success")) {
          console.log("🎤 Microphone connected successfully!");
          this.microphoneConnected = true;
        }
        if (e.is("microphone-connect:failure")) {
          console.warn("🎤 Failed to connect microphone:", e.reason);
        }

        // 📼 Handle tape embed events
        if (e.is("tape:frames")) {
          const { tapeId, frames, totalFrames } = e.content;
          // Extract tape code from tapeId (format: "kidlisp-CODE")
          const tapeCode = tapeId?.startsWith("kidlisp-") ? tapeId.slice(8) : tapeId;
          const tapeEmbed = this.tapeEmbeds.get(tapeCode);
          if (tapeEmbed) {
            console.log(`📼 KidLisp: Received ${frames?.length || 0} frames for tape !${tapeCode}`);
            tapeEmbed.frames = frames || [];
            tapeEmbed.totalFrames = totalFrames;
            tapeEmbed.isLoading = false;
            if (frames && frames.length > 0) {
              tapeEmbed.width = frames[0].width;
              tapeEmbed.height = frames[0].height;
            }
            api.needsPaint();
          }
        }
        if (e.is("tape:preloaded")) {
          const { tapeId, frameCount } = e.content;
          const tapeCode = tapeId?.startsWith("kidlisp-") ? tapeId.slice(8) : tapeId;
          const tapeEmbed = this.tapeEmbeds.get(tapeCode);
          if (tapeEmbed) {
            console.log(`📼 KidLisp: Tape !${tapeCode} preloaded with ${frameCount} frames`);
            // Frames will come via tape:frames event
          }
        }
        if (e.is("tape:preload-error")) {
          const { tapeId, error } = e.content;
          const tapeCode = tapeId?.startsWith("kidlisp-") ? tapeId.slice(8) : tapeId;
          const tapeEmbed = this.tapeEmbeds.get(tapeCode);
          if (tapeEmbed) {
            console.error(`📼 KidLisp: Failed to load tape !${tapeCode}:`, error);
            tapeEmbed.isLoading = false;
            tapeEmbed.loadError = error;
          }
        }
      },
      receive: (message, api) => {
        if (message.type === "host:playback") this.hostPlayback = message.content?.playing === true;
        if (message.type === "kidlisp:data") {
          for (const handle of this.jsonData?.values() || []) {
            if (handle.id === message.content.id) Object.assign(handle, message.content);
          }
          api.needsPaint();
        }
        this.richFlow?.receive(message, api);
      },
      leave: () => { this.hushAll(); this.richFlow?.stop(); },
    };
  }

  // 🎤 Get fun default mic value when microphone is not connected
  // Returns a value from 0 to 1 based on the selected animation mode
  getMicDefaultValue() {
    const { frameCount } = this;
    
    switch (this.micDefaultMode) {
      case "sine":
        // Gentle sine wave oscillation (0.1 to 0.3 range for subtlety)
        return 0.2 + Math.sin(frameCount * 0.05) * 0.1;
      
      case "noise":
        // Fuzzy static/noise effect
        return (this.execution ? this.seededRandom() : Math.random()) * 0.15;
      
      case "pulse":
        // Rhythmic pulse (every ~2 seconds at 120fps)
        const pulseFreq = 240; // frames between pulses
        const pulsePhase = frameCount % pulseFreq;
        return pulsePhase < 30 ? Math.sin((pulsePhase / 30) * Math.PI) * 0.4 : 0;
      
      case "static":
        // Just return 0 (boring but predictable)
        return 0;
      
      default:
        // Default to sine wave
        return 0.2 + Math.sin(frameCount * 0.05) * 0.1;
    }
  }

  // 🎤 Request microphone connection (called when mic is accessed)
  requestMicrophoneConnection(api) {
    if (this.microphoneApi && !this.microphoneApi.connected) {
      if (
        this.microphoneApi.permission === "granted" &&
        api?.sound?.enabled?.()
      ) {
        console.log("🎤 Auto-connecting microphone (mic accessed)");
        this.microphoneApi.connect();
      } else if (this.microphoneApi.permission !== "granted") {
        // Log request for permission (one-time)
        if (!this.micPermissionRequested) {
          this.microphoneApi.requestPermission?.();
          console.log("🎤 Microphone permission needed for 'mic' global - please grant access");
          this.micPermissionRequested = true;
        }
      }
    }
  }

  // Seeded random number generator for isolated state per instance
  seededRandom() {
    // Simple linear congruential generator for deterministic sequences
    this.randomState = (this.randomState * 1664525 + 1013904223) % 4294967296;
    return this.randomState / 4294967296;
  }

  // 🌀 CHAOS MODE EVALUATOR
  // Generate artistic visuals from invalid/random input.
  // The input is hashed to create deterministic but varied output.
  evaluateChaos(source, api) {
    if (!api.wipe || !api.ink || !api.box) {
      console.log("🌀 Chaos mode: Missing required API functions");
      return;
    }
    
    const chaos = this.chaosMode;
    const width = api.screen?.width || 256;
    const height = api.screen?.height || 256;
    
    // Create a seeded random from the source string for deterministic output
    let seed = 0;
    for (let i = 0; i < source.length; i++) {
      seed = ((seed << 5) - seed) + source.charCodeAt(i);
      seed = seed & seed;
    }
    const seededRand = () => {
      seed = (seed * 1664525 + 1013904223) % 4294967296;
      return (seed >>> 0) / 4294967296;
    };
    
    // Animate based on frame count
    const frame = api.num?.frame || this.frameCount || 0;
    
    // Choose a chaos visual mode based on source hash
    const mode = Math.abs(seed) % 6;
    
    console.log(`🌀 Chaos mode rendering (mode ${mode}): "${source.substring(0, 30)}..."`);
    
    switch (mode) {
      case 0: // Rainbow static - each character = colored pixel
        api.wipe(0, 0, 0);
        for (let i = 0; i < source.length && i < 1000; i++) {
          const char = source.charCodeAt(i);
          const x = (i * 7 + char) % width;
          const y = Math.floor(i / (width / 7)) * 3 % height;
          const hue = ((char * 37 + frame) % 360);
          // Convert hue to RGB
          const [r, g, b] = this.hueToRgb(hue);
          api.ink(r, g, b);
          api.box(x, y, 3, 3);
        }
        break;
        
      case 1: // Pulsing concentric circles based on text length
        {
          const bg = Math.floor(seededRand() * 40);
          api.wipe(bg, bg, bg + 20);
          const numCircles = Math.min(source.length / 5, 20);
          for (let i = 0; i < numCircles; i++) {
            const radius = (i + 1) * (Math.min(width, height) / numCircles / 2);
            const pulse = Math.sin((frame + i * 10) * 0.05) * 0.3 + 0.7;
            const hue = ((i * 30 + seed) % 360);
            const [r, g, b] = this.hueToRgb(hue);
            api.ink(Math.floor(r * pulse), Math.floor(g * pulse), Math.floor(b * pulse), 150);
            // Draw circle as a series of boxes (simple approximation)
            this.drawChaosCircle(api, width / 2, height / 2, radius * pulse, 2);
          }
        }
        break;
        
      case 2: // Wave interference pattern
        {
          api.wipe(10, 10, 30);
          const step = 4;
          for (let y = 0; y < height; y += step) {
            for (let x = 0; x < width; x += step) {
              const wave1 = Math.sin((x + frame) * 0.05 + seed * 0.01);
              const wave2 = Math.cos((y - frame * 0.5) * 0.03 + source.length * 0.1);
              const wave3 = Math.sin((x + y + frame * 0.3) * 0.02);
              const intensity = (wave1 + wave2 + wave3 + 3) / 6;
              const hue = ((x + y + seed) % 360);
              const [r, g, b] = this.hueToRgb(hue);
              api.ink(Math.floor(r * intensity), Math.floor(g * intensity), Math.floor(b * intensity));
              api.box(x, y, step, step);
            }
          }
        }
        break;
        
      case 3: // Text DNA helix
        {
          api.wipe(20, 10, 30);
          const chars = source.slice(0, 100);
          for (let i = 0; i < chars.length; i++) {
            const char = chars.charCodeAt(i);
            const t = (i / chars.length) * Math.PI * 4 + frame * 0.02;
            const x1 = width / 2 + Math.sin(t) * (width / 4);
            const x2 = width / 2 - Math.sin(t) * (width / 4);
            const y = (i / chars.length) * height;
            
            const depth = (Math.sin(t) + 1) / 2;
            const size = 3 + depth * 5;
            
            // Strand 1
            const [r1, g1, b1] = this.hueToRgb((char * 10 + frame) % 360);
            api.ink(r1, g1, b1, Math.floor(100 + depth * 155));
            api.box(x1 - size / 2, y, size, size);
            
            // Strand 2
            const [r2, g2, b2] = this.hueToRgb((char * 10 + 180 + frame) % 360);
            api.ink(r2, g2, b2, Math.floor(100 + (1 - depth) * 155));
            api.box(x2 - size / 2, y, size, size);
            
            // Connector
            if (i % 5 === 0) {
              api.ink(100, 100, 100, 80);
              const lineY = y;
              const minX = Math.min(x1, x2);
              const maxX = Math.max(x1, x2);
              api.box(minX, lineY, maxX - minX, 1);
            }
          }
        }
        break;
        
      case 4: // Matrix rain from characters
        {
          api.wipe(0, 10, 0);
          const cols = Math.floor(width / 8);
          for (let col = 0; col < cols; col++) {
            const colSeed = (seed + col * 97) & 0xFFFF;
            const speed = 1 + (colSeed % 3);
            const offset = (frame * speed + colSeed) % (height + 100);
            
            for (let i = 0; i < 15; i++) {
              const charIdx = (col + i * 7) % source.length;
              const y = offset - i * 10;
              if (y >= 0 && y < height) {
                const fade = 1 - (i / 15);
                const bright = Math.floor(100 + fade * 155);
                api.ink(0, bright, 0);
                api.box(col * 8, y, 6, 8);
              }
            }
          }
        }
        break;
        
      case 5: // Kaleidoscope from source
      default:
        {
          const bgHue = seed % 360;
          const [bgR, bgG, bgB] = this.hueToRgb(bgHue);
          api.wipe(Math.floor(bgR * 0.2), Math.floor(bgG * 0.2), Math.floor(bgB * 0.2));
          
          const segments = 8;
          const cx = width / 2;
          const cy = height / 2;
          
          for (let i = 0; i < Math.min(source.length, 50); i++) {
            const char = source.charCodeAt(i);
            const r = (char % 100) + 20 + Math.sin(frame * 0.02 + i) * 20;
            const baseAngle = (i / 50) * Math.PI * 2 + frame * 0.01;
            
            for (let seg = 0; seg < segments; seg++) {
              const angle = baseAngle + (seg / segments) * Math.PI * 2;
              const x = cx + Math.cos(angle) * r;
              const y = cy + Math.sin(angle) * r;
              
              const hue = (char * 7 + seg * 45 + frame) % 360;
              const [pr, pg, pb] = this.hueToRgb(hue);
              api.ink(pr, pg, pb, 200);
              api.box(x - 2, y - 2, 4, 4);
            }
          }
        }
        break;
    }
    
    return undefined;
  }
  
  // Helper: Convert hue (0-360) to RGB
  hueToRgb(hue) {
    const h = hue / 60;
    const c = 255;
    const x = Math.floor(c * (1 - Math.abs(h % 2 - 1)));
    
    if (h < 1) return [c, x, 0];
    if (h < 2) return [x, c, 0];
    if (h < 3) return [0, c, x];
    if (h < 4) return [0, x, c];
    if (h < 5) return [x, 0, c];
    return [c, 0, x];
  }
  
  // Helper: Draw a circle using boxes (for chaos mode)
  drawChaosCircle(api, cx, cy, radius, thickness) {
    const steps = Math.max(16, Math.floor(radius * 0.5));
    for (let i = 0; i < steps; i++) {
      const angle = (i / steps) * Math.PI * 2;
      const x = cx + Math.cos(angle) * radius - thickness / 2;
      const y = cy + Math.sin(angle) * radius - thickness / 2;
      api.box(x, y, thickness, thickness);
    }
  }

  // Main parsing method - handles both single expressions and multi-line input
  parse(input) {
    if (this.execution) {
      if (typeof input !== "string" || input.length > 1000000) this.execution.fail("SOURCE_BUDGET", "KidLisp source exceeds 1,000,000 characters", "parse");
      let depth = 0;
      for (const char of maskStringsAndComments(input)) {
        if (char === "(" && ++depth > this.execution.maxDepth) this.execution.fail("PARSE_DEPTH", "KidLisp source nesting exceeds evaluation depth", "parse");
        if (char === ")" && --depth < 0) this.execution.fail("PARSE_SYNTAX", "Unexpected closing parenthesis", "parse");
      }
    }
    const parseStart = this.startTiming('parse');
    // 🏃‍♂️ Handle comma-separated expressions for compact one-liners
    // Transform "blue, ink rainbow, repeat 100 line" into "(blue) (ink rainbow) (repeat 100 line)"
    if (maskStringsAndComments(input).includes(",") && !input.includes("\n")) {
      // Only process comma syntax for single-line input to avoid conflicts with multi-line
      const expressions = splitOutsideStrings(input, ",").map(expr => expr.trim()).filter(expr => expr.length > 0);

      // Auto-wrap each comma-separated expression in parentheses if needed
      const wrappedExpressions = expressions.map(expr => {
        // Skip if already wrapped in parentheses or is just a single token
        if (expr.startsWith("(") && expr.endsWith(")")) {
          return expr;
        }
        // Check if it looks like a function call or command
        if (/^[a-zA-Z_$]\w*/.test(expr)) {
          return inked(expr) || `(${expr})`;
        }
        // For other cases (like just numbers or strings), leave as-is
        return expr;
      });

      // Join them with spaces for normal parsing
      input = wrappedExpressions.join(" ");
    }

    // Handle multi-line kidlisp input by auto-wrapping function calls
    if (input.includes("\n")) {
      const lines = input
        .split("\n")
        .map((line) => {
          // Strip inline comments (everything after a semicolon outside strings)
          return stripLineComment(line).trim();
        })
        .filter((line) => line.length > 0);

      const wrappedLines = lines.map((line, index) => {
        // Handle comma-separated expressions within a single line
        if (maskStringsAndComments(line).includes(",")) {
          const expressions = splitOutsideStrings(line, ",").map(expr => expr.trim()).filter(expr => expr.length > 0);
          const wrappedExpressions = expressions.map(expr => {
            if (expr.startsWith("(") && expr.endsWith(")")) {
              return expr;
            }
            if (/^[a-zA-Z_$]\w*/.test(expr)) {
              return inked(expr) || `(${expr})`;
            }
            return expr;
          });
          return wrappedExpressions.join(" ");
        }

        // Check if this line is likely a continuation of a multi-line expression
        const isContinuation =
          index > 0 &&
          // Line starts with an identifier but not at the beginning of the input
          /^[a-zA-Z_]\w*/.test(line) &&
          !line.startsWith("(") &&
          // Previous line ends with an incomplete expression (has opening paren or is incomplete)
          maskStringsAndComments(lines[index - 1]).includes("(") &&
          maskStringsAndComments(lines[index - 1]).split("(").length >
          maskStringsAndComments(lines[index - 1]).split(")").length;

        // Check if line starts with a timing expression like "1.5s" or "2s..."
        const timingMatch = line.match(/^(\d*\.?\d+[s]\.\.\.?)\s+(.+)$/);
        if (timingMatch && !line.startsWith("(")) {
          // Line starts with timing expression followed by other content
          // Keep it as a flat structure: 1.5s (zoom 0.75) becomes a single tokenized line
          // Don't auto-wrap, let the tokenizer handle it naturally
          return line;
        }

        // If line doesn't start with ( and looks like a function call, wrap it
        // BUT don't wrap if it's likely a continuation line
        if (
          !line.startsWith("(") &&
          /^[a-zA-Z_]\w*/.test(line) &&
          !isContinuation
        ) {
          return inked(line) || `(${line})`;
        }
        return line;
      });

      // Join lines and parse as single input
      input = wrappedLines.join(" ");
    }

    // Pre-validation: Check for common syntax errors before parsing
    const validationErrors = [];
    const errorPositions = new Set(); // Track character positions with errors
    
    // Parens and quotes inside strings or comments don't count toward balance.
    const masked = maskStringsAndComments(input);
    // Check parenthesis balance
    let parenBalance = 0;
    let lastOpenParen = -1;
    for (let i = 0; i < masked.length; i++) {
      const char = masked[i];
      if (char === '(') {
        parenBalance++;
        lastOpenParen = i;
      }
      if (char === ')') {
        parenBalance--;
        // Negative balance means more closing than opening
        if (parenBalance < 0) {
          validationErrors.push('Too many closing parentheses');
          errorPositions.add(i);
          break;
        }
      }
    }
    
    if (parenBalance > 0) {
      validationErrors.push(`Missing ${parenBalance} closing parenthes${parenBalance === 1 ? 'is' : 'es'}`);
      // Mark the last unclosed opening parenthesis
      if (lastOpenParen >= 0) {
        errorPositions.add(lastOpenParen);
      }
      // Also mark positions of all unclosed opening parens
      let tempBalance = 0;
      for (let i = 0; i < masked.length; i++) {
        if (masked[i] === '(') {
          tempBalance++;
          if (tempBalance > (parenBalance === 0 ? -1 : 0)) {
            errorPositions.add(i);
          }
        }
        if (masked[i] === ')') tempBalance--;
      }
    }
    
    // Check for unmatched quotes
    let lastDoubleQuote = -1;
    let lastSingleQuote = -1;
    let doubleQuoteCount = 0;
    let singleQuoteCount = 0;
    
    for (let i = 0; i < masked.length; i++) {
      if (masked[i] === '"') {
        doubleQuoteCount++;
        lastDoubleQuote = i;
      }
      if (masked[i] === "'") {
        singleQuoteCount++;
        lastSingleQuote = i;
      }
    }
    
    if (doubleQuoteCount % 2 !== 0) {
      validationErrors.push('Unmatched double quote');
      if (lastDoubleQuote >= 0) errorPositions.add(lastDoubleQuote);
    }
    
    if (singleQuoteCount % 2 !== 0) {
      validationErrors.push('Unmatched single quote');
      if (lastSingleQuote >= 0) errorPositions.add(lastSingleQuote);
    }
    
    // Store validation errors for syntax highlighting, but don't block execution
    if (validationErrors.length > 0) {
      const sourcePrefix = this.embeddedSourceId ? `[$${this.embeddedSourceId}] ` : '';
      console.error(`❌ ${sourcePrefix}KidLisp Validation Failed:`, validationErrors.join(', '));

      if (isKidlispConsoleEnabled()) {
        let firstPos = null;
        if (errorPositions && errorPositions.size > 0) {
          firstPos = Math.min(...Array.from(errorPositions));
        }
        const loc = typeof firstPos === "number" ? kidlispOffsetToLineCol(input, firstPos) : undefined;
        postKidlispConsole(
          "error",
          `❌ ${sourcePrefix}KidLisp validation failed: ${validationErrors.join(', ')}`,
          loc ? { kind: "validation", loc, embeddedSource: this.embeddedSourceId } : { kind: "validation", embeddedSource: this.embeddedSourceId },
        );
      }

      this.lastValidationErrors = validationErrors;
      this.errorPositions = errorPositions; // Store error positions for syntax highlighting
      // Don't return early - allow partial parsing to continue
    } else {
      // Clear previous validation errors on successful validation
      this.lastValidationErrors = null;
      this.errorPositions = null;
    }

    // Allow parser to recover by auto-closing missing parentheses (helps legacy pieces)
    let parserInput = input;
    if (validationErrors.length > 0 && /Missing \d+ closing parenthesis/.test(validationErrors.join(' '))) {
      const missingCountMatch = validationErrors.join(' ').match(/Missing (\d+) closing parenthes/);
      const missingCount = missingCountMatch ? parseInt(missingCountMatch[1], 10) : 0;
      if (missingCount > 0) {
        const sourcePrefix = this.embeddedSourceId ? `[$${this.embeddedSourceId}] ` : '';
        parserInput = `${input}\n${')'.repeat(missingCount)}`;
        // Only log to dev console, not to KidLisp console (Monaco editor handles the visual)
        console.warn(`⚠️ ${sourcePrefix}KidLisp auto-balanced ${missingCount} missing parenthesis${missingCount === 1 ? '' : 'es'}`);

        // Skip console output for auto-balance - it's noise when code still runs
        // Monaco editor decorations handle the visual feedback
      }
    }

    try {
      const tokens = tokenizeForParser(parserInput);
      // console.log(`🔍 Tokenized:`, tokens);
      const parsed = readFromTokens(tokens);
      // console.log(`🔍 Parsed result:`, parsed);
      this.ast = parsed; // 🎯 Actually assign the parsed result to this.ast!
      this.endTiming('parse', parseStart);
      return parsed;
    } catch (error) {
      const sourcePrefix = this.embeddedSourceId ? `[$${this.embeddedSourceId}] ` : '';
      console.error(`❌ ${sourcePrefix}KidLisp Parse Error:`, error.message);

      if (isKidlispConsoleEnabled()) {
        const offset = typeof error?.kidlispOffset === "number" ? error.kidlispOffset : null;
        const loc = typeof offset === "number" ? kidlispOffsetToLineCol(parserInput, offset) : undefined;
        postKidlispConsole(
          "error",
          `❌ ${sourcePrefix}KidLisp parse error: ${error.message}`,
          loc ? { kind: "parse", loc, embeddedSource: this.embeddedSourceId } : { kind: "parse", embeddedSource: this.embeddedSourceId },
        );
      }

      this.lastParseError = error;
      this.endTiming('parse', parseStart);
      return []; // Return empty AST instead of crashing
    }
  }

  // 🫵 Tap
  tap(api) {
    if (this.tapper) {
      withKidlispConsoleCapture(() => this.evaluate(this.tapper, api));
    }
  }

  // ✏️ Draw
  draw(api, env) {
    if (this.drawer) {
      withKidlispConsoleCapture(() => this.evaluate(this.drawer, api, env));
    }
  }

  // 🎵 Melody playback methods
  parseMelodyString(melodyString) {
    // Delegate to the shared melody parser
    return parseMelody(melodyString);
  }

  // Register + start a melody. Shared by the `melody` and `clock` builtins
  // (the latter delegates here when given a string arg — "nice synergy" with
  // the clock piece). Returns the melody string (def-like: re-runs are no-ops).
  // Stop every sustained voice. Leaving a piece, or reloading it, must not
  // leave a tone humming.
  hushAll() {
    for (const handle of this.hums?.values?.() || []) { try { handle.kill?.(0.05); } catch {} }
    this.hums?.clear?.();
  }

  voiceGlyph(api, env, glyphArg, moodArg = "plain", tagArg = "kidlisp", noteArg, durationArg = 1) {
    if (!api.speak || !api.sound?.enabled?.()) return;
    const value = arg => Array.isArray(arg) ? this.evaluate(arg, api, env || this.localEnv) : arg;
    const word = arg => unquoteString(String(value(arg)));
    const glyph = word(glyphArg), mood = word(moodArg), tag = word(tagArg);
    if (!glyphName(glyph) || !Object.hasOwn(voiceMoods, mood) || !/^[a-z][a-z0-9_-]{0,31}$/.test(tag)) return;
    const opts = { provider: "jeffrey", mood, tag, glyph: true };
    let key = glyph.toUpperCase() + ":" + mood;
    if (noteArg !== undefined) {
      const match = /^([a-g])([#b]?)([2-6])$/i.exec(word(noteArg));
      const seconds = Number(word(durationArg));
      if (!match || !Number.isFinite(seconds) || seconds < 0.25 || seconds > 4) return;
      const pitchClass = { c: 0, d: 2, e: 4, f: 5, g: 7, a: 9, b: 11 }[match[1].toLowerCase()];
      const midi = (Number(match[3]) + 1) * 12 + pitchClass + (match[2] === "#" ? 1 : match[2] ? -1 : 0);
      if (midi < 36 || midi > 95) return;
      opts.singMidi = midi;
      opts.singMilliseconds = Math.round(seconds * 1000);
      key += ":" + midi + ":" + opts.singMilliseconds;
    }
    // A held paint call sounds once. A timer or a change of note can retrigger it.
    const paint = api.paintCount ?? this.frameCount;
    const last = this.speechFrames.get(key);
    if (this.speechFrames.size > 256) {
      for (const [entry, frame] of this.speechFrames) if (paint - frame > 1) this.speechFrames.delete(entry);
    }
    if (last !== undefined && paint - last <= 1) {
      this.speechFrames.set(key, paint);
      return;
    }
    if (opts.singMidi === undefined) {
      const now = performance.now();
      if (now - this.lastSpeechTime < 200) return;
      this.lastSpeechTime = now;
    }
    this.speechFrames.set(key, paint);
    api.speak(glyph, "neutral:0", "cloud", opts);
  }

  runMelody(api, args = []) {
    if (args.length === 0) return;

    // Quotes optional; every NON-numeric arg is a note channel (space-joined →
    // parallel tracks). Numeric args are IGNORED — there is no BPM param anymore;
    // tempo is the global second-based clock (1 plain note = 1s, `.` subdivides,
    // `,` multiplies). Bare notes work: (clock cdefg), (clock ceg dfa).
    const isNum = (s) => /^-?\d*\.?\d+$/.test(s);
    const parts = [];
    for (let i = 0; i < args.length; i++) {
      const a = unquoteString(String(args[i]));
      if (isNum(a)) continue; // ignore legacy/extra numeric args (no-op BPM)
      parts.push(a);
    }
    const melodyString = parts.join(" ").trim();
    if (!melodyString) return;

    const melodyId = melodyString;
    // def-like: already registered → no-op (this runs every frame).
    if (this.melodies.has(melodyId)) return;

    // Make sure the global AC time authority is syncing (same source clock.mjs
    // uses) so this._now() is server-locked and all clients play in phase.
    api.clock?.resync?.();

    // Parse single / parallel (space) / sequential (`>`) with full per-note
    // timbre. baseTempo MELODY_BASE_MS: noteMs = duration * 500 → plain 2.0 = 1s.
    const parsed = parseSequentialMelody(melodyString, 4);
    const melodyState = buildMelodyState(parsed, { baseTempo: MELODY_BASE_MS });
    if (!melodyState) return;
    melodyState.isPlaying = false;

    this.melodies.set(melodyId, melodyState);
    this.melodyByString.set(melodyString, melodyState); // for source highlighting

    // Kick playback immediately (first note selected on this frame).
    this.updateMelodies(api);

    return melodyString;
  }

  // ── Global synced clock (AC time authority) ───────────────────────────────
  // Mirror clock.mjs: read the server-synced UTC time so every client agrees and
  // animation/notes are musically locked. Capture the smoothed offset each frame.
  _syncClock(api) {
    if (this.execution) return;
    try {
      const c = api?.clock;
      if (!c?.time) return;
      // Periodically pull a fresh offset from the authority (disk.mjs blends it
      // 25%/fetch, so repeated resyncs converge); throttle to ~2s.
      const local = Date.now();
      if (!this._lastResync || local - this._lastResync > 2000) {
        c.resync?.();
        this._lastResync = local;
      }
      const t = c.time();
      if (t && typeof t.getTime === "function") {
        // The authority's offset moves in steps (a quarter of each 2 s fetch's
        // round-trip estimate), and every step shifted the beat grid — an
        // audible wobble, and a slide over the first ~20 s as it converged.
        // In the first 10 s (the authority's first fetch lands then) a jump
        // over 50 ms is taken whole. After that one slow round-trip must not
        // move the beat: follow at 2 ms per second, a tempo change no one can
        // hear, rising to 1% only while far behind; only a jump over a second
        // is taken whole.
        const target = t.getTime() - local;
        const last = this._clockSlewAt;
        this._clockSlewAt = local;
        this._clockSince ??= local;
        const d = target - (this._clockOffset || 0);
        const settling = local - this._clockSince < 10000;
        if (last === undefined || Math.abs(d) > (settling ? 50 : 1000)) {
          this._clockOffset = target;
        } else {
          const rate = Math.min(0.01, Math.max(0.002, Math.abs(d) / 5000));
          const step = Math.max(0.05, (local - last) * rate);
          this._clockOffset = (this._clockOffset || 0) + Math.max(-step, Math.min(step, d));
        }
      }
    } catch {}
  }
  // Synced UTC ms (falls back to local time when no clock API / static stub).
  _now() {
    return this.execution ? this.execution.timeMs : Date.now() + (this._clockOffset || 0);
  }

  // ── Tempo: musical time as a function of synced time ───────────────────────
  // `(tempo r)` plays everything r times as fast; `(tempo lo hi seconds)` sways
  // the rate between lo and hi once every `seconds`, by itself. The rate is a
  // sine of the synced clock, m + a·sin(2πt/P), so musical time is its closed
  // integral and every client is at the same place in the music without
  // keeping any state: τ(t) = m·t − a·P/2π·cos(2πt/P).
  _rate(t) {
    const c = this.tempoCurve;
    if (!c) return 1;
    const m = (c.lo + c.hi) / 2, a = (c.hi - c.lo) / 2;
    return c.period > 0 ? m + a * Math.sin((2 * Math.PI * t) / c.period) : m;
  }
  _musicTime(t) {
    const c = this.tempoCurve;
    if (!c) return t;
    const m = (c.lo + c.hi) / 2, a = (c.hi - c.lo) / 2;
    if (!(c.period > 0) || a === 0) return m * t;
    return m * t - ((a * c.period) / (2 * Math.PI)) * Math.cos((2 * Math.PI * t) / c.period);
  }
  // The synced time at which musical time reaches `tau` (Newton, from now).
  _wallAt(tau) {
    if (!this.tempoCurve) return tau;
    const now = this._now();
    let t = now + (tau - this._musicTime(now)) / this._rate(now);
    for (let i = 0; i < 3; i++) t -= (this._musicTime(t) - tau) / this._rate(t);
    return t;
  }

  // ── Multi-track melody scheduler (absolute UTC time) ──────────────────────
  // Each channel/track derives its CURRENT note from the global synced clock
  // (this._now()), so all clients are phase-locked and notes align with Ns timers
  // (1s = 1 beat = 1 plain note). No accumulation/drift; a backgrounded tab just
  // resumes at the correct absolute note. Called once per frame from sim().
  updateMelodies(api) {
    this._syncClock(api); // refresh synced-time offset from the AC authority
    const wall = this._now();
    this._rateNow = this._rate(wall);
    const now = this._musicTime(wall); // melodies run on musical time (tempo)
    for (const [, ms] of this.melodies) this._advanceMelody(api, ms, now);
  }

  _advanceMelody(api, ms, now) {
    if (!ms) return;
    if (ms.type === "parallel") {
      for (const ts of ms.trackStates) this._selectNote(api, ms, ts, ts.track, now);
    } else if (ms.type === "sequential") {
      this._advanceSequential(api, ms, now);
    } else {
      this._selectNote(api, ms, ms, ms.notes, now);
    }
  }

  // Cache a cumulative-start timeline (ms offsets) for a note array on its state.
  //
  // The starts then get p-center corrected: a note is pulled earlier by its own
  // perceptual attack lag, so what lands on the beat is where the note is HEARD
  // to begin rather than the sample at which it physically starts. Without this
  // a line that alternates a fast wave with a slow one plays perfectly on the
  // grid and sounds like it is limping — the effect Wessel describes on p. 50
  // and asks synthesis software to give composers control over. The correction
  // is mean-zero and never changes `_loopMs`, so tempo and loop alignment are
  // untouched; only the spacing inside the bar moves.
  _timeline(st, notes) {
    if (st._starts && st._starts.length === notes.length) return;
    const starts = [];
    let acc = 0;
    for (const n of notes) {
      starts.push(acc);
      acc += (n.duration || 1) * MELODY_BASE_MS;
    }
    st._starts = applyPCenterShifts(starts, notes);
    st._loopMs = acc;
  }

  // Pick the note sounding at `now` (for the highlighter), and send every onset
  // from it up to `horizon` ahead with its own time, so the worklet starts each
  // on its sample whenever the frame that sent it fell. Times are absolute
  // synced ms; `origin + now` is this track's absolute now. Onsets at or past
  // `limit` belong to the next chunk of a `>` sequence and are left to it.
  _selectNote(api, ms, st, notes, now, origin = 0, limit = Infinity, horizon = origin + now + this._lookahead() * (this._rateNow || 1), current = true) {
    if (!notes || notes.length === 0) return;
    this._timeline(st, notes);
    if (st._loopMs <= 0) return;
    if (st._tempoEpoch !== this._tempoEpoch) {
      st._tempoEpoch = this._tempoEpoch;
      st._lastStart = undefined;
    }
    this._warm(api, st, notes);
    const pos = ((now % st._loopMs) + st._loopMs) % st._loopMs;
    let idx = 0;
    for (let i = 0; i < st._starts.length; i++) {
      if (st._starts[i] <= pos) idx = i;
      else break;
    }
    ms.isPlaying = true;
    // Preserve the highlighter's (index-1) playhead contract.
    const playhead = (idx + 1) % notes.length;
    if (current && st === ms) ms.index = playhead;
    else if (current) st.noteIndex = playhead;
    if (current) {
      st._nowIdx = idx; // what is heard now (onsets ahead of it are only sent)
      st._nowPos = pos;
    }
    const offset = this.execution ? 0 : this._clockOffset || 0;
    let k = idx;
    let base = origin + now - pos;
    for (let n = 0; n <= notes.length; n++) {
      const start = base + st._starts[k];
      if (start >= limit || start > horizon) break;
      if (!(start <= st._lastStart)) {
        st._lastStart = start;
        st._lastIdx = k;
        // A late onset (a resumed tab, a stalled frame) still sounds unless
        // it is well into its slot; `at` is the local wall-clock to be heard at.
        const slotMs = (notes[k].duration || 1) * MELODY_BASE_MS;
        const local = this._wallAt(start) - offset;
        this._playNote(api, notes[k], false, local + Math.min(80, slotMs / 2), this.execution ? undefined : local);
      }
      if (++k === notes.length) {
        k = 0;
        base += st._loopMs;
      }
    }
  }

  // Sequential `>`: a global timeline over all sequences (each loopCount×loopMs);
  // map the absolute time into the active chunk (one loop of one sequence) and
  // schedule it. Near a chunk's end the next chunk is scheduled too, so its
  // first onset is sent ahead like any other.
  // 🎤 A strip of each sung track's glyphs across the top, below the corner
  // label: the one being heard lit, with a bar filling across its note, the
  // sung ones dim and the ones to come bright — enough to sing along to.
  paintSingAlong($) {
    if (!this.melodies?.size || !$.screen) return;
    const rows = [];
    const add = (st, notes) => {
      if (!notes || st?._nowIdx === undefined) return;
      const cells = [];
      notes.forEach((n, i) => {
        if (n.note && n.note !== "rest" && n.waveType?.startsWith("sing:")) cells.push(i);
      });
      if (cells.length) rows.push({ st, notes, cells });
    };
    for (const ms of this.melodies.values()) {
      const seq = ms.type === "sequential" ? ms.currentSequenceState : ms;
      if (!seq) continue;
      if (seq.type === "parallel") for (const ts of seq.trackStates || []) add(ts, ts.track);
      else add(seq, seq.notes);
    }
    if (!rows.length) return;
    const w = $.screen.width;
    for (let size = w >= 260 ? 2 : 1, y = 22, r = 0; r < rows.length; r++) {
      const { st, notes, cells } = rows[r];
      const cw = 6 * size, ch = 10 * size, gap = 3 * size;
      let cur = -1;
      for (let c = 0; c < cells.length; c++) if (cells[c] <= st._nowIdx) cur = c;
      const from = cur >= 0 ? st._starts[cells[cur]] : 0;
      const to = cur >= 0 && cur + 1 < cells.length ? st._starts[cells[cur + 1]] : st._loopMs;
      const frac = cur >= 0 ? Math.max(0, Math.min(1, (st._nowPos - from) / Math.max(1, to - from))) : 0;
      let x = Math.floor((w - (cells.length * (cw + gap) - gap)) / 2);
      for (let c = 0; c < cells.length; c++) {
        const glyph = notes[cells[c]].waveType.split(":")[1] || "?";
        if (c === cur) {
          $.ink(255, 223, 145).box(x - size, y - size, cw + 2 * size, ch + 2 * size);
          $.ink(14, 22, 34).write(glyph, { x, y, size });
          $.ink(255, 223, 145).box(x - size, y + ch + 2 * size, Math.max(1, Math.round((cw + 2 * size) * frac)), size);
        } else {
          $.ink(...(c < cur ? [110, 120, 140, 160] : [235, 240, 250, 230])).write(glyph, { x, y, size });
        }
        x += cw + gap;
      }
      y += ch + 6 * size;
    }
  }

  // Offline renders have no audio clock to send ahead to.
  _lookahead() {
    return this.execution ? 0 : MELODY_LOOKAHEAD_MS;
  }

  // Sung glyphs and samples render once, ahead, rather than a beat late.
  // Retried each frame until sound is on (a warm before then does nothing).
  _warm(api, st, notes) {
    if (st._warmed || !api.sound?.enabled?.()) return;
    st._warmed = true;
    for (const n of notes) this._playNote(api, n, true);
  }

  _advanceSequential(api, ms, now) {
    const seqs = ms.sequences || [];
    if (seqs.length === 0) return;
    if (!ms._seqTimeline || ms._seqTimeline.length !== seqs.length) {
      const segs = [];
      let acc = 0;
      for (const s of seqs) {
        const loopMs = sequenceDurationBeats(s) * MELODY_BASE_MS;
        const segMs = loopMs * (s.loopCount || 1);
        segs.push({ start: acc, segMs, loopMs });
        acc += segMs;
      }
      ms._seqTimeline = segs;
      ms._seqTotalMs = acc;
      ms._seqStates = [];
    }
    if (ms._seqTotalMs <= 0) return;
    const stateFor = (i) => (ms._seqStates[i] ||= buildSequenceState(seqs[i]));
    for (let i = 0; i < seqs.length; i++) {
      const seq = stateFor(i);
      if (!seq) continue;
      if (seq.type === "parallel") for (const ts of seq.trackStates) this._warm(api, ts, ts.track);
      else this._warm(api, seq, seq.notes);
    }
    const pos = ((now % ms._seqTotalMs) + ms._seqTotalMs) % ms._seqTotalMs;
    let si = 0;
    for (let i = 0; i < ms._seqTimeline.length; i++) {
      if (ms._seqTimeline[i].start <= pos) si = i;
      else break;
    }
    if (ms.currentSequence !== si || !ms.currentSequenceState) {
      ms.currentSequence = si;
      ms.currentSequenceState = stateFor(si);
    }
    const seg = ms._seqTimeline[si];
    if (seg.loopMs <= 0) return;
    const horizon = now + this._lookahead() * (this._rateNow || 1);
    const play = (seq, local, chunkStart, loopMs, current = true) => {
      if (!seq) return;
      const limit = chunkStart + loopMs;
      if (seq.type === "parallel") {
        for (const ts of seq.trackStates) this._selectNote(api, ms, ts, ts.track, local, chunkStart, limit, horizon, current);
      } else {
        this._selectNote(api, ms, seq, seq.notes, local, chunkStart, limit, horizon, current);
      }
    };
    const inSeg = pos - seg.start;
    const local = inSeg % seg.loopMs;
    const chunkStart = now - local;
    const chunkEnd = chunkStart + seg.loopMs;
    play(ms.currentSequenceState, local, chunkStart, seg.loopMs);
    if (chunkEnd - now < this._lookahead() * (this._rateNow || 1)) {
      const ni = inSeg - local + seg.loopMs < seg.segMs ? si : (si + 1) % seqs.length;
      play(stateFor(ni), 0, chunkEnd, ms._seqTimeline[ni].loopMs, false);
    }
  }

  // A pending lookup only prepares the sample for a future beat.
  _clockSample(api, code) {
    const key = code || "";
    let entry = this.clockSamples.get(key);
    if (entry && (!entry.retryAt || Date.now() < entry.retryAt)) return entry;
    entry = {};
    this.clockSamples.set(key, entry);
    const load = async () => {
      if (code) {
        const result = await loadPaintingAsAudio("#" + code, {
          preload: api.net?.preload, sound: api.sound, get: api.get, sampleId: "stample:" + code,
        });
        if (result) return { id: result.sampleId, frames: result.sampleData.length };
      } else {
        const saved = api.store?.["stample:sample"] || await api.store?.retrieve?.("stample:sample", "local:db");
        if (saved?.data?.length) {
          const id = saved.id || "stample";
          api.sound.registerSample(id, Array.isArray(saved.data) ? saved.data : Array.from(saved.data), saved.sampleRate);
          return { id, frames: saved.data.length };
        }
      }
    };
    load().then(sample => {
      if (sample) Object.assign(entry, sample);
      else entry.retryAt = Date.now() + 5000;
    }).catch(() => { entry.retryAt = Date.now() + 5000; });
    return entry;
  }

  _playNote(api, noteData, preloadOnly = false, deadline, at) {
    const note = noteData.note;
    if (!note || note === "rest" || !api.sound?.synth) return;
    const type = noteData.waveType || "sine";
    const glyph = type.startsWith("sing:");
    const sample = type === "sample" || type === "stample";
    if (preloadOnly && !glyph && !sample) return;
    const tone = this.noteToTone(note, noteData.octave);
    // A faster tempo shortens each note. A sung glyph is rendered per length,
    // so its length moves in 50 ms steps rather than every frame.
    const rate = this.tempoCurve ? this._rateNow || 1 : 1;
    let sonicMs =
      ((noteData.sonicDuration != null
        ? noteData.sonicDuration
        : noteData.duration || 1) * MELODY_BASE_MS) / rate;
    if (rate !== 1 && glyph) sonicMs = Math.max(50, Math.round(sonicMs / 50) * 50);
    const volume = noteData.volume ?? 0.8;
    if (glyph || sample) {
      if (!api.sound.enabled?.()) return;
      if (deadline !== undefined && Date.now() > deadline) preloadOnly = true;
      const hz = api.sound.freq(tone) + (typeof noteData.toneShift === "number" ? noteData.toneShift : 0);
      if (glyph) {
        soundClockGlyph(api.speak, type, hz, sonicMs, volume, preloadOnly, deadline, at);
      } else {
        const entry = this._clockSample(api, noteData.stampleCode);
        if (preloadOnly) return;
        if (entry.id) {
          const frames = sonicMs / 1000 * api.sound.sampleRate * hz / 440;
          api.sound.play(entry.id, { pitch: hz, volume, deadline, at, to: Math.min(1, frames / entry.frames) });
        } else {
          api.sound.synth({ type: "sine", tone: 120, duration: 0.035, attack: 0.002, decay: 1, volume: 0.23 * volume, at });
        }
      }
      return;
    }
    const struck = !!noteData.struck;
    const opts = {
      type,
      tone,
      duration: (sonicMs / 1000) * 0.98,
      attack: struck ? 0.005 : 0.01,
      decay: struck ? 0.9 : 0.99,
      volume,
      at,
    };
    if (typeof noteData.toneShift === "number" && noteData.toneShift !== 0) {
      opts.toneShift = noteData.toneShift;
    }
    api.sound.synth(opts);
  }

  // Convert note letter to frequency
  noteToTone(note, octave = null) {
    // Delegate to the shared melody parser
    return noteToTone(note, octave);
  }

  // CORE OPTIMIZATION HELPER: Check if expression contains a variable
  containsVariable(expr, varName) {
    if (typeof expr === "string") {
      return expr === varName;
    }
    if (typeof expr === "number") {
      return false;
    }
    if (Array.isArray(expr)) {
      return expr.some((subExpr) => this.containsVariable(subExpr, varName));
    }
    return false;
  }

  // Helper function to create a deep copy of a form
  createFormCopy(templateForm, api) {
    // Create a new Form using the same geometry data (like CUBEL) but fresh transform state
    // Determine the geometry type from the template form
    let geometryData = api.CUBEL; // Default to CUBEL

    // If we want to support other geometry types in the future, we could check templateForm.type
    // For now, all cube:N instances use CUBEL geometry

    const copy = new api.Form(
      geometryData,  // Use the appropriate geometry data
      {
        color: templateForm.color ? [...templateForm.color] : undefined,
        alpha: templateForm.alpha
      },
      {
        pos: [0, 0, 0],  // Start with clean transform state
        rot: [0, 0, 0],
        scale: [1, 1, 1]
      }
    );

    // Copy other properties that might be needed
    copy.primitive = templateForm.primitive;
    copy.type = templateForm.type;
    copy.texture = templateForm.texture;
    copy.colorModifier = templateForm.colorModifier;
    copy.gradients = templateForm.gradients;

    return copy;
  }

  // Create global environment (cached for performance)
  getGlobalEnv() {
    if (this.globalEnvCache) {
      return this.globalEnvCache;
    }

    // The voices take their args RAW (a note must not be evaluated — `c4` is a
    // color in this language). So their numeric args have to be evaluated by hand,
    // which keeps `(bell c4 (* amplitude 2))` working while the note stays a note.
    const numArg = (api, env, raw, fallback) => {
      if (raw === undefined || raw === null) return fallback;
      if (typeof raw === "number") return raw;
      const v = this.fastEval(raw, api, env || this.localEnv);
      const n = typeof v === "number" ? v : parseFloat(v);
      return Number.isFinite(n) ? n : fallback;
    };

    // A thick line through points: one quad per segment, a disc at each joint.
    // Here rather than in the graphics library, whose own thick outlines fill
    // the whole shape (circle, tri, shape) or draw nothing (box).
    const thickPath = (api, pts, t, closed) => {
      const n = pts.length, r = t / 2;
      for (let i = 0; i < (closed ? n : n - 1); i++) {
        const [ax, ay] = pts[i], [bx, by] = pts[(i + 1) % n];
        const m = Math.hypot(bx - ax, by - ay) || 1, nx = (-(by - ay) / m) * r, ny = ((bx - ax) / m) * r;
        api.shape({ points: [ax + nx, ay + ny, bx + nx, by + ny, bx - nx, by - ny, ax - nx, ay - ny], filled: true, thickness: 1 });
        if (t >= 3) api.circle(ax, ay, r, true);
      }
      if (!closed && t >= 3) api.circle(pts[n - 1][0], pts[n - 1][1], r, true);
    };
    // The pixel width a mode word like "outline:3" asks for, or 0.
    const edge = (m) => (typeof m === "string" && m.includes("outline:") ? parseInt(m.split(":")[1]) || 0 : 0);
    const nums = (api, list) => list.map((a) => (typeof a === "number" ? a : this.evaluate(a, api, this.localEnv)));

    this.globalEnvCache = {
      // once: (api, args) => {
      //   console.log("Oncing...", args);
      //   if (this.drawer) this.evaluate(this.drawer, api);
      // },
      now: (api, args) => {
        if (args.length === 2) {
          const name = unquoteString(args[0]);
          if (this.globalDef.hasOwnProperty(name)) {
            this.globalDef[name] = args[1];
          } else {
            console.warn("🚫🧠 Not defined:", name);
          }
          return args[1];
        }
        console.error("❗ Invalid `now`. Wrong number of arguments.");
      },
      // Program Architecture
      def: (api, args, env) => {
        if (args.length === 2) {
          const name = unquoteString(args[0]);
          // Validate the identifier.
          if (!validIdentifierRegex.test(name)) {
            // console.warn("Invalid identifier name (use underscores instead of dashes):", name);
            return;
          }

          // If we're in a local environment (like inside a repeat loop),
          // define the variable in the current local environment
          if (this.localEnvLevel > 0) {
            this.localEnv[name] = args[1];
          } else {
            // Otherwise, define globally as before
            if (!Object.prototype.hasOwnProperty.call(this.globalDef, name)) {
              this.globalDef[name] = args[1];
            } else {
              // Variable already defined, skip redefinition
            }
          }
          return args[1];
        }
        console.error("❗ Invalid `def`. Wrong number of arguments.");
      },
      die: (api, args) => {
        const name = unquoteString(args[0]);
        const def = this.globalDef[name];
        if (def) {
          delete this.globalDef[name];
          def.kill?.(); // Kill a sound or the object has a destructor.
        }
      },
      later: (api, args) => {
        if (args.length >= 2) {
          const name = args[0]; // The first argument as the name.
          let params = [];
          let body = null;

          // Iterate over the arguments starting from the second item.
          args.slice(1).forEach((arg, index) => {
            if (Array.isArray(arg) && body === null) {
              // body = [arg];
              body = args.slice(index + 1);
            } else if (body === null) {
              params.push(arg);
            }
          });

          if (body === null) {
            console.error("No body found in arguments for 'later' function.");
            return;
          }

          this.globalDef[name] = { body, params }; // Assign the array to the global definitions under the name.

          if (VERBOSE) {
            console.log(
              `Latered '${name}' as:`,
              this.globalDef[name],
              "with parameters:",
              params,
            );
          }

          return body;
        }
      },
      net: {
        handles: (api) => {
          const iter = { iterable: true, data: [] };
          if (!this.networkCache.handles) {
            this.networkCache.handles = "loading";
            fetch("/api/handles")
              .then((response) => response.json())
              .then((data) => {
                // console.log("👱 Handles:", data);
                this.networkCache.handles = data.handles;
                iter.data = data.handles;
                api.needsPaint(); // 🖌️ Always require a paint after any network fetch.
              })
              .catch((error) => console.warn(error));
          } else if (Array.isArray(this.networkCache.handles)) {
            iter.data = this.networkCache.handles;
          }
          return iter;
        },
      },
      tap: (api, args) => {
        this.tapper = args;
      },
      draw: (api, args) => {
        this.drawer = args;
      },
      // 🫳 The other half of a press. `tap` fires when the hand lands; `lift` fires
      // when it leaves. A button that can be pushed but never released is not a
      // button — it's a switch that only goes one way.
      lift: (api, args) => {
        this.lifter = args;
      },
      fetch: (api, args) => {
        // A packed work may carry a local copy of its public JSON resource.
        const url = unquoteString(String(checkPackMode() && args[1] !== undefined ? args[1] : args[0]));
        this.jsonData ||= new Map();
        if (!this.jsonData.has(url)) {
          const handle = { kidlispData: true, status: "loading", url, id: `json-${Date.now()}-${Math.random()}` };
          this.jsonData.set(url, handle);
          api.send({ type: "kidlisp:json", content: { id: handle.id, url } });
        }
        return this.jsonData.get(url);
      },
      get: (_api, args) => {
        const value = args[0]?.kidlispData ? args[0].value : args[0];
        const key = unquoteString(String(args[1]));
        return value && Object.hasOwn(value, key) ? value[key] : null;
      },
      listen: (_api, args) => ({ richText: true, kind: "listen", data: args[0] }),
      heading: (_api, args) => richNode("heading", args.map(value => value?.richText ? value : unquoteString(String(value)))),
      paragraph: (_api, args) => richNode("paragraph", args.map(value => value?.richText ? value : unquoteString(String(value)))),
      link: (_api, args) => richLink(unquoteString(String(args[0])), unquoteString(String(args[1]))),
      flow: (api, args) => {
        this.richFlow ||= new RichTextFlow();
        if (this.hostPlayback !== undefined) this.richFlow.receive({type: "host:playback", content: {playing: this.hostPlayback}}, api);
        this.richFlowActive = true;
        this.richFlow.paint(api, args.map(value => value?.richText ? value : unquoteString(String(value))));
      },
      if: (api, args, env) => {
        if (!args || args.length < 1) {
          console.error("❗ Invalid `if`. Wrong number of arguments.");
          return false;
        }
        // (if test then... else other...): the bare word `else` splits the body.
        const split = args.indexOf("else");
        const evaled = this.evaluate(args[0], api, env);
        const then = split < 0 ? args.slice(1) : args.slice(1, split);
        const other = split < 0 ? [] : args.slice(split + 1);
        const run = (forms) => { let out; for (const form of forms) out = this.evaluate(form, api, env); return out; };
        // The value is the branch's last form, so (def v (if ...)) works.
        if (evaled) return then.length ? run(then) : 1;
        return other.length ? run(other) : 0;
      },
      once: (api, args, env) => {
        if (!args || args.length < 1) {
          console.error("❗ Invalid `once`. Wrong number of arguments.");
          return;
        }

        // Create a unique key for this once block based on its entire content
        const onceKey = JSON.stringify(args);

        // Only execute if this exact once block hasn't been executed before
        if (!this.onceExecuted.has(onceKey)) {
          this.onceExecuted.add(onceKey);
          // Evaluate all the arguments (expressions) in the once block
          let result;
          for (const arg of args) {
            result = this.evaluate(arg, api, env);
          }
          return result;
        }

        // Return undefined if already executed
        return undefined;
      },
      not: (api, args, env) => {
        if (!args || args.length < 1) {
          console.error("❗ Invalid `not`. Wrong number of arguments.");
          return false;
        }

        const evaled = this.evaluate(args[0], api, env);

        if (!evaled) {
          // Execute body expressions
          args.slice(1).forEach((expr) => {
            this.evaluate(expr, api, env);
          });
        }

        return !evaled;
      },
      // Fill/Outline mode commands (Processing-style)
      fill: (api) => {
        // Set global fill mode - all subsequent shapes will be filled
        // Usage: (fill)
        this.fillMode = true;
        return undefined;
      },
      outline: (api) => {
        // Set global outline mode - all subsequent shapes will be outlined
        // Usage: (outline)
        this.fillMode = false;
        return undefined;
      },
      stroke: (api) => {
        // Alias for outline (Processing compatibility)
        // Usage: (stroke)
        this.fillMode = false;
        return undefined;
      },
      nofill: (api) => {
        // Alias for outline (Processing compatibility)
        // Usage: (nofill)
        this.fillMode = false;
        return undefined;
      },
      nostroke: (api) => {
        // Alias for fill (Processing compatibility - no stroke means filled)
        // Usage: (nostroke)
        this.fillMode = true;
        return undefined;
      },
      range: (api, args) => {
        // console.log("Range detected:", args);
        if (args.length === 3) {
          const array = args[0].data; // Assume `{iterable: true, data: Array}`.
          const startIndex = max(0, floor(args[1]));
          const endIndex = max(0, floor(args[2]));
          // console.log("Range:", array.length, startIndex, endIndex);

          if (
            Array.isArray(array) &&
            typeof startIndex === "number" &&
            typeof endIndex === "number"
          ) {
            return { iterable: true, data: array.slice(startIndex, endIndex) };
          } else {
            console.error(
              "❗ Invalid arguments for `range`. Expected an array and two numbers.",
            );
          }
        } else {
          console.error("❗ Invalid `range`. Wrong number of arguments.");
        }
      },
      // 🧠 Logical Operators
      ">": (api, args, env) => {
        if (!args || args.length < 2) {
          console.error("❗ Invalid `>`. Wrong number of arguments.");
          return false;
        }
        const left = this.evaluate(args[0], api, env),
          right = this.evaluate(args[1], api, env);
        if (left > right) {
          // With a body, run it; bare, answer true. (Evaluating an empty body
          // draws the no-code checkerboard and returns undefined.)
          return args.length > 2
            ? this.evaluate(args.slice(2), api, env)
            : true;
        } else {
          return false;
        }
      },
      "<": (api, args, env) => {
        if (!args || args.length < 2) {
          console.error("❗ Invalid `<`. Wrong number of arguments.");
          return false;
        }
        const left = this.evaluate(args[0], api, env),
          right = this.evaluate(args[1], api, env);
        if (left < right) {
          // With a body, run it; bare, answer true. (Evaluating an empty body
          // draws the no-code checkerboard and returns undefined.)
          return args.length > 2
            ? this.evaluate(args.slice(2), api, env)
            : true;
        } else {
          return false;
        }
      },
      "=": (api, args, env) => {
        if (!args || args.length < 2) {
          console.error("❗ Invalid `=`. Wrong number of arguments.");
          return false;
        }
        const left = this.evaluate(args[0], api, env),
          right = this.evaluate(args[1], api, env);
        if (left === right) {
          // If there are additional arguments, evaluate them, otherwise return true
          return args.length > 2
            ? this.evaluate(args.slice(2), api, env)
            : true;
        } else {
          return false;
        }
      },
      // ➗ Mathematical Operators
      floor: (_api, [value = 0]) => typeof value === "number" ? Math.floor(value) : 0,
      ceil: (_api, [value = 0]) => typeof value === "number" ? Math.ceil(value) : 0,
      round: (_api, [value = 0]) => typeof value === "number" ? Math.round(value) : 0,
      // The rest of the arithmetic Whistlegraph pieces lean on (piece census
      // 2026-10-10: abs 34%, hypot 13%, exp, pow, atan2, sqrt). Pure, so they
      // take evaluated numbers; anything else reads as 0.
      abs: (_api, [value = 0]) => typeof value === "number" ? Math.abs(value) : 0,
      sqrt: (_api, [value = 0]) => typeof value === "number" && value >= 0 ? Math.sqrt(value) : 0,
      tan: (_api, [value = 0]) => typeof value === "number" ? Math.tan(value) : 0,
      exp: (_api, [value = 0]) => typeof value === "number" ? Math.exp(value) : 0,
      sign: (_api, [value = 0]) => typeof value === "number" ? Math.sign(value) : 0,
      pow: (_api, [base = 0, power = 1]) => typeof base === "number" && typeof power === "number" ? Math.pow(base, power) : 0,
      atan2: (_api, [y = 0, x = 0]) => typeof y === "number" && typeof x === "number" ? Math.atan2(y, x) : 0,
      hypot: (_api, args = []) => Math.hypot(...args.map(v => typeof v === "number" ? v : 0)),
      clamp: (_api, [value = 0, lo = 0, hi = 1]) => typeof value === "number" ? Math.max(lo, Math.min(hi, value)) : 0,
      // 🫙 Pools: fixed-capacity records (kidlisp/PIECE-IL.md §3.1). Spawn
      // fills a free slot, or the oldest when full; each binds the fields as
      // locals for the body, writes numbers back, and `kill` frees the slot.
      // (mesh name (cube w h d r g b) (cube x y z w h d r g b) (face …) (tri …)):
      // geometry built once, numbers only; drawn by place.
      mesh: (api, args = [], env) => {
        const name = unquoteString(String(args[0] ?? ""));
        if (!name) return 0;
        if (this.meshes.has(name)) return this.meshes.get(name).id;
        const parts = args.slice(1).filter(Array.isArray).map((part) => [String(part[0]), ...part.slice(1).map((a) => numArg(api, env, a, 0))]);
        try {
          const built = buildMesh(parts);
          const id = ++this.meshSerial;
          this.meshes.set(name, { id, name, verts: built.verts, faces: built.faces });
          return id;
        } catch (error) { console.warn("mesh " + name + ": " + (error?.message || error)); return 0; }
      },
      // (camera x y z [yaw pitch fov near]): where the frame is seen from, in the piece's pixels.
      camera: (api, args = [], env) => {
        const v = args.map((a) => numArg(api, env, a, 0));
        this.camera27 = sceneCamera(v[0] ?? 0, v[1] ?? 0, v[2] ?? 0, v[3] ?? 0, v[4] ?? 0, args.length > 5 ? v[5] : 60, api.screen?.width ?? 0, api.screen?.height ?? 0, this.camera27 || new Float32Array(27), args.length > 6 ? v[6] : 1);
        if (this.lightDir) { this.camera27[24] = this.lightDir[0]; this.camera27[25] = this.lightDir[1]; this.camera27[26] = this.lightDir[2]; }
        return 0;
      },
      // (light x y z): the direction the sun shines towards. The camera carries it.
      light: (api, args = [], env) => {
        const v = normalize(args.slice(0, 3).map((a) => numArg(api, env, a, 0)));
        this.lightDir = v;
        if (this.gpuActive && this.gpuFrame) { this.gpuFrame.light(v[0], v[1], v[2]); return 0; }
        if (this.camera27) { this.camera27[24] = v[0]; this.camera27[25] = v[1]; this.camera27[26] = v[2]; }
        return 0;
      },
      // (place name x y z [yaw pitch roll scale]): a mesh at a pose. On the GPU
      // path the frame records it; on the CPU the projector draws it with tri.
      place: (api, args = [], env) => {
        const mesh = this.meshes.get(unquoteString(String(args[0] ?? "")));
        if (!mesh) return 0;
        const v = args.slice(1).map((a) => numArg(api, env, a, 0));
        const [x = 0, y = 0, z = 0, yaw = 0, pitch = 0, roll = 0] = v, scale = args.length > 7 ? v[6] : 1;
        if (this.gpuActive && this.gpuFrame) {
          if (!this.gpuFrame.meshes.has(mesh.id)) this.gpuFrame.defineMesh(mesh.id, mesh);
          this.gpuFrame.place(mesh.id, x, y, z, yaw, pitch, roll, scale);
          return 1;
        }
        if (!this.camera27) this.camera27 = sceneCamera(0, 0, 0, 0, 0, 60, api.screen?.width ?? 0, api.screen?.height ?? 0);
        const alpha = this.inkState?.[3] ?? 255;
        return projectMesh(this.camera27, placeMesh(mesh, x, y, z, yaw, pitch, roll, scale), (x1, y1, x2, y2, x3, y3, depth, r, g, b) => {
          api.ink?.(r, g, b, alpha);
          api.tri?.(x1, y1, x2, y2, x3, y3);
        });
      },
      pool: (api, args = [], env) => {
        const name = unquoteString(String(args[0] ?? ""));
        if (!name) return 0;
        if (this.pools.has(name)) return this.pools.get(name).count;
        const cap = Math.max(1, Math.min(4096, Math.floor(numArg(api, env, args[1], 16))));
        const fields = args.slice(2).map((f) => unquoteString(String(f))).filter(Boolean);
        this.pools.set(name, { name, cap, fields, data: new Float64Array(cap * Math.max(1, fields.length)), alive: new Uint8Array(cap), born: new Uint32Array(cap), count: 0, serial: 0 });
        return 0;
      },
      spawn: (api, args = [], env) => {
        const pool = this.pools.get(unquoteString(String(args[0] ?? "")));
        if (!pool) return -1;
        let slot = -1;
        for (let i = 0; i < pool.cap; i++) if (!pool.alive[i]) { slot = i; break; }
        if (slot < 0) { slot = 0; for (let i = 1; i < pool.cap; i++) if (pool.born[i] < pool.born[slot]) slot = i; }
        else pool.count++;
        pool.alive[slot] = 1; pool.born[slot] = ++pool.serial;
        const n = pool.fields.length, base = slot * n;
        for (let i = 0; i < n; i++) pool.data[base + i] = 0;
        for (const setting of args.slice(1)) {
          if (!Array.isArray(setting) || setting.length < 2) continue;
          const f = pool.fields.indexOf(unquoteString(String(setting[0])));
          if (f >= 0) pool.data[base + f] = numArg(api, env, setting[1], 0);
        }
        this.execution?.consume(["spawn"], 1);
        return slot;
      },
      each: (api, args = [], env) => {
        const pool = this.pools.get(unquoteString(String(args[0] ?? "")));
        if (!pool) return 0;
        const body = args.slice(1), n = pool.fields.length;
        const prevLocalEnv = this.localEnv;
        this.localEnvLevel += 1;
        if (!this.localEnvStore[this.localEnvLevel]) this.localEnvStore[this.localEnvLevel] = Object.create(null);
        const loopEnv = this.localEnvStore[this.localEnvLevel];
        for (const key in loopEnv) delete loopEnv[key];
        const base = { ...prevLocalEnv, ...env };
        for (const key in base) loopEnv[key] = base[key];
        this.localEnv = loopEnv;
        this.execution?.consume(["each"], pool.cap);
        let result, visited = 0;
        const order = pool.order && pool.order.length ? pool.order : null;
        const limit = order ? order.length : pool.cap;
        try {
          for (let step = 0; step < limit; step++) {
            const slot = order ? order[step] : step;
            if (!pool.alive[slot]) continue;
            visited++;
            const at = slot * n;
            for (let i = 0; i < n; i++) loopEnv[pool.fields[i]] = pool.data[at + i];
            loopEnv.slot = slot;
            this.killing = false;
            for (const form of body) { result = this.evaluate(form, api, this.localEnv); if (this.killing) break; }
            if (this.killing) { pool.alive[slot] = 0; pool.count = Math.max(0, pool.count - 1); this.killing = false; }
            else for (let i = 0; i < n; i++) { const v = loopEnv[pool.fields[i]]; if (typeof v === "number") pool.data[at + i] = v; }
          }
        } finally { this.localEnvLevel -= 1; this.localEnv = prevLocalEnv; }
        return visited;
      },
      kill: () => { this.killing = true; return 0; },
      // 🧮 Kernels (kidlisp-kernel.mjs): the WebGPU-safe subset, declared once and run over a pool.
      kernel: (api, args = []) => {
        this.kernels ||= new Map();
        const name = unquoteString(String(args[0] ?? ""));
        if (this.kernels.has(name)) return 0;
        try { const plan = compileKernel(["kernel", ...args]); this.kernels.set(plan.name, { plan, backend: kernelBackend(plan) }); }
        catch (error) { console.warn("Kernel " + name + ": " + (error?.message || error)); }
        return 0;
      },
      run: (api, args = []) => {
        const k = this.kernels?.get(unquoteString(String(args[0] ?? "")));
        return k ? runKernelOverPool(k.plan, k.backend, this, api, unquoteString(String(args[1] ?? "")), args[2] ? unquoteString(String(args[2])) : undefined) : 0;
      },
      gpu: (api, args = []) => {
        const k = this.kernels?.get(unquoteString(String(args[0] ?? "")));
        return k ? runKernelOnGPU(k.plan, k, this, api, unquoteString(String(args[1] ?? "")), args[2] ? unquoteString(String(args[2])) : undefined) : 0;
      },
      // (rank name field [-1]): the order `each` visits live slots, by a field.
      // The painter's algorithm in a bounded form: sort once, draw back to front.
      rank: (api, args = [], env) => {
        const pool = this.pools.get(unquoteString(String(args[0] ?? "")));
        if (!pool) return 0;
        const f = pool.fields.indexOf(unquoteString(String(args[1] ?? "")));
        if (f < 0) { pool.order = null; return 0; }
        const sign = numArg(api, env, args[2], 1) < 0 ? -1 : 1, n = pool.fields.length;
        const live = [];
        for (let slot = 0; slot < pool.cap; slot++) if (pool.alive[slot]) live.push(slot);
        live.sort((a, b) => sign * (pool.data[a * n + f] - pool.data[b * n + f]) || a - b);
        pool.order = live;
        this.execution?.consume(["rank"], live.length);
        return live.length;
      },
      alive: (api, args = []) => this.pools.get(unquoteString(String(args[0] ?? "")))?.count ?? 0,
      empty: (api, args = []) => { const pool = this.pools.get(unquoteString(String(args[0] ?? ""))); if (pool) { pool.alive.fill(0); pool.count = 0; } return 0; },
      // 🎤 Hums: sustained voices with a ceiling (§3.2). `hum` starts one by
      // name, `tune` moves its tone and volume, `hush` stops it. Leaving hushes all.
      hum: (api, args = [], env) => {
        const name = unquoteString(String(args[0] ?? ""));
        if (!name || this.hums.has(name)) return this.hums.has(name) ? 1 : 0;
        if (!api.sound?.synth || this.hums.size >= 16) return 0;
        const toneOf = (raw, fallback) => typeof raw === "string" && /^[a-g][#b]?[0-9]$/i.test(raw) ? raw.toLowerCase() : numArg(api, env, raw, fallback);
        const handle = api.sound.synth({ type: unquoteString(String(args[1] ?? "sine")), tone: toneOf(args[2], 440), duration: Infinity, volume: numArg(api, env, args[3], 0.5), attack: numArg(api, env, args[4], 0.01), decay: numArg(api, env, args[5], 0.9) });
        if (handle) this.hums.set(name, handle);
        return handle ? 1 : 0;
      },
      tune: (api, args = [], env) => {
        const handle = this.hums.get(unquoteString(String(args[0] ?? "")));
        if (!handle) return 0;
        const props = {};
        if (args[1] !== undefined) props.tone = typeof args[1] === "string" && /^[a-g][#b]?[0-9]$/i.test(args[1]) ? args[1].toLowerCase() : numArg(api, env, args[1], 440);
        if (args[2] !== undefined) props.volume = numArg(api, env, args[2], 0.5);
        try { handle.update?.(props); } catch {}
        return 1;
      },
      hush: (api, args = []) => {
        const name = unquoteString(String(args[0] ?? ""));
        if (!name) { this.hushAll(); return 0; }
        const handle = this.hums.get(name);
        if (handle) { try { handle.kill?.(0.05); } catch {} this.hums.delete(name); }
        return 0;
      },
      // 🎮 Input the console has (§3.3): `(key "space")` and `(pad "leftx")` /
      // `(pad "a")` read the state the last events left, 0 when nothing.
      key: (api, args = []) => (this.keysDown.has(unquoteString(String(args[0] ?? "")).toLowerCase()) ? 1 : 0),
      pad: (api, args = []) => { const v = this.padState[unquoteString(String(args[0] ?? "")).toLowerCase()]; return typeof v === "number" ? v : 0; },
      max: (api, args, env) => {
        // Simply evaluate each argument in the current environment
        const nums = args
          .map((arg) => this.evaluate(arg, api, this.localEnv))
          .filter((value) => typeof value === "number" && !isNaN(value));
        return nums.length > 0 ? Math.max(...nums) : 0;
      },
      min: (api, args, env) => {
        // Simply evaluate each argument in the current environment
        const nums = args
          .map((arg) => this.evaluate(arg, api, this.localEnv))
          .filter((value) => typeof value === "number" && !isNaN(value));
        return nums.length > 0 ? Math.min(...nums) : 0;
      },
      sin: (api, args = []) => {
        // If no argument provided, use frame count * 0.01 as time-based oscillator
        if (args.length === 0) {
          return Math.sin(this.frameCount * 0.01);
        }
        // Otherwise, evaluate the argument and return its sine
        const value = this.evaluate(args[0], api, this.localEnv);
        return typeof value === "number" ? Math.sin(value) : 0;
      },
      cos: (api, args = []) => {
        // If no argument provided, use frame count * 0.01 as time-based oscillator
        if (args.length === 0) {
          return Math.cos(this.frameCount * 0.01);
        }
        // Otherwise, evaluate the argument and return its cosine
        const value = this.evaluate(args[0], api, this.localEnv);
        return typeof value === "number" ? Math.cos(value) : 0;
      },
      "+": (api, args, env) => {
        const values = args.map((arg) => (isList(arg) ? arg : colorOr(arg, this.evaluate(arg, api, this.localEnv))));
        if (values.some(Array.isArray)) return spread(values, (a, b) => a + b);
        return values.reduce((acc, v) => acc + (typeof v === "number" ? v : 0), 0);
      },
      "-": (api, args, env) => {
        if (args.length === 0) return 0;
        const values = args.map((arg) => (isList(arg) ? arg : colorOr(arg, this.evaluate(arg, api, this.localEnv))));
        if (values.some(Array.isArray)) return spread(values.length === 1 ? [0, values[0]] : values, (a, b) => a - b);
        const [first, ...rest] = values.map((v) => (typeof v === "number" ? v : 0));
        return rest.length ? rest.reduce((acc, v) => acc - v, first) : -first;
      },
      "*": (api, args, env) => {
        const values = args.map((arg) => (isList(arg) ? arg : colorOr(arg, this.evaluate(arg, api, this.localEnv))));
        if (values.some(Array.isArray)) return spread(values, (a, b) => a * b);
        return values.reduce((acc, v) => acc * (typeof v === "number" ? v : 0), 1);
      },
      mul: (api, args, env) => {
        // Alias for * (multiplication operator)
        const values = args.map((arg) => (isList(arg) ? arg : colorOr(arg, this.evaluate(arg, api, this.localEnv))));
        if (values.some(Array.isArray)) return spread(values, (a, b) => a * b);
        return values.reduce((acc, v) => acc * (typeof v === "number" ? v : 0), 1);
      },
      "/": (api, args, env) => {
        if (args.length === 0) return 0;
        const values = args.map((arg) => (isList(arg) ? arg : colorOr(arg, this.evaluate(arg, api, this.localEnv))));
        const over = (a, b) => (b !== 0 ? a / b : a); // dividing by nothing leaves it alone
        if (values.some(Array.isArray)) return spread(values, over);
        const [first, ...rest] = values;
        return rest.reduce((acc, v) => over(acc, typeof v === "number" ? v : 1), typeof first === "number" ? first : 0);
      },
      "%": (api, args, env) => {
        // Simply evaluate each argument in the current environment and apply modulo
        if (args.length < 2) return 0;
        const first = this.evaluate(args[0], api, this.localEnv);
        const second = this.evaluate(args[1], api, this.localEnv);
        const a = typeof first === "number" ? first : 0;
        const b = typeof second === "number" ? second : 1;
        return b !== 0 ? a % b : 0;
      },
      mod: (api, args, env) => {
        // Alias for % (modulo operator)
        if (args.length < 2) return 0;
        const first = this.evaluate(args[0], api, this.localEnv);
        const second = this.evaluate(args[1], api, this.localEnv);
        const a = typeof first === "number" ? first : 0;
        const b = typeof second === "number" ? second : 1;
        return b !== 0 ? a % b : 0;
      },
      // Random number generation
      random: (api, args) => {
        // (random) - returns 0-255
        // (random max) - returns 0-max
        // (random min max) - returns min-max
        if (args.length === 0) {
          return Math.floor(this.seededRandom() * 256);
        } else if (args.length === 1) {
          const max = args[0];
          return Math.floor(this.seededRandom() * max);
        } else if (args.length >= 2) {
          const min = args[0];
          const max = args[1];
          return Math.floor(this.seededRandom() * (max - min + 1)) + min;
        }
      },
      // Check if an image URL is ready to be pasted
      "ready?": (api, args) => {
        // (ready? url) - returns true if image is loaded, false otherwise
        if (args.length === 0) return false;

        const url = unquoteString(args[0]?.toString() || "");
        if (!url) return false;

        // Access the global paintings cache from disk.mjs
        // We need to get this from the API context
        const paintings = api.paintings || {};
        return paintings[url] && paintings[url] !== "fetching";
      },
      // Paint API
      resolution: (api, args) => {
        // Handle special fraction keywords
        if (args.length === 1 && typeof args[0] === "string") {
          const fraction = args[0];
          let divisor;
          let trackingFlag;

          switch (fraction) {
            case "half":
              divisor = 2;
              trackingFlag = "halfResolutionApplied";
              break;
            case "third":
              divisor = 3;
              trackingFlag = "thirdResolutionApplied";
              break;
            case "fourth":
              divisor = 4;
              trackingFlag = "fourthResolutionApplied";
              break;
            default:
              // Not a recognized fraction keyword, treat as regular resolution call
              (api.res ?? api.resolution)?.(...args);
              return;
          }

          // Initialize tracking if not exists
          if (!this[trackingFlag]) {
            this[trackingFlag] = false;
          }

          // Only apply fractional resolution once to prevent repeated scaling
          if (!this[trackingFlag]) {
            const currentWidth = api.screen?.width || 256;
            const currentHeight = api.screen?.height || 256;

            // Set resolution to the fraction of current dimensions
            const newWidth = Math.floor(currentWidth / divisor);
            const newHeight = Math.floor(currentHeight / divisor);

            (api.res ?? api.resolution)?.(newWidth, newHeight);
            if (api.res) this.layer0Fresh = true;
            this[trackingFlag] = true;

            console.log(
              `🔄 ${fraction} resolution applied: ${currentWidth}x${currentHeight} → ${newWidth}x${newHeight}`,
            );
          } else {
            console.log(
              `🔄 ${fraction} resolution already applied, skipping to prevent squashing`,
            );
          }
        } else {
          // Regular resolution call with explicit dimensions. The piece gets a
          // buffer of its own (`res`): the screen and its label keep their size.
          (api.res ?? api.resolution)?.(...args);
          // A new size starts the drawing layer over: its old pixels were
          // drawn for another grid and would sit in a corner of this one.
          if (api.res && String(args) !== this.resAsked) {
            this.layer0Fresh = true;
            this.resAsked = String(args);
          }
          // Reset all fraction resolution flags when explicit dimensions are set
          this.halfResolutionApplied = false;
          this.thirdResolutionApplied = false;
          this.fourthResolutionApplied = false;
        }
      },
      res: (api, args) => this.getGlobalEnv().resolution(api, args), // short for resolution
      wipe: (api, args) => {
        const processedArgs = processArgStringTypes(args);

        const performWipe = () => {
          api.wipe?.(processedArgs);
        };

        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, performWipe);
          return;
        }

        performWipe();
        // console.log("🧹 Wipe completed, first pixel now:", api.screen?.pixels?.[0], api.screen?.pixels?.[1], api.screen?.pixels?.[2], api.screen?.pixels?.[3]);
      },
      coat: (api, args, env) => {
        // Apply a translucent color layer over existing content
        // Usage: (coat "red" 128) - red with 50% alpha
        // Usage: (coat fade:red-blue:45 64) - fade with 25% alpha
        if (args.length < 1) {
          console.error("❗ coat requires at least a color argument");
          return;
        }

        let color = args[0];
        const alpha = args.length >= 2 ? args[1] : 128; // Default to 50% alpha

        // Skip preprocessing fade strings - let the gradient system handle dynamic evaluation
        // This allows :frame keywords to be evaluated during each rendering frame

        // Store current ink state to restore later
        const previousInk = this.inkState;
        const previousInkSet = this.inkStateSet;

        // Set ink to the coat color
        if (typeof color === "string" && color.startsWith("fade:")) {
          // Handle fade strings with alpha - follow neobrush pattern
          // But first, evaluate any frame expressions in the fade string
          let evaluatedColor = color;
          
          // Check if fade string contains frame-based direction
          const fadeParts = color.split(":");
          if (fadeParts.length >= 3) {
            const fadePrefix = fadeParts[0]; // "fade"
            const colors = fadeParts[1]; // "black-red-rainbow-red-black"
            const direction = fadeParts[2]; // "frame" or expression

            // Try to evaluate the direction part
            let evaluatedDirection = direction;
            try {
              // Check if it's already a number
              const numericValue = parseFloat(direction);
              if (!isNaN(numericValue)) {
                evaluatedDirection = direction; // Keep as string
              } else {
                // Try to evaluate as KidLisp expression/variable
                let evalResult;

                // Try expanding as fast math (e.g., "frame*80") before fallback
                const expanded = this.expandFastMathMacros(direction);
                if (Array.isArray(expanded)) {
                  evalResult = this.fastEval(expanded, api, env);
                } else {
                  // Special handling for function names like "frame"
                  const globalEnv = this.getGlobalEnv();
                  if (globalEnv[direction] && typeof globalEnv[direction] === "function") {
                    // It's a function, call it with the API
                    evalResult = globalEnv[direction](api, []);
                  } else {
                    // Try to evaluate as expression or variable
                    evalResult = this.evaluate(direction, api, env);
                  }
                }

                // Convert result to string for the fade string
                evaluatedDirection = String(evalResult);
              }
            } catch (error) {
              console.warn("Failed to evaluate fade direction in coat:", direction, error);
              evaluatedDirection = direction; // Fallback to original
            }

            // Reconstruct the fade string with evaluated direction
            evaluatedColor = `${fadePrefix}:${colors}:${evaluatedDirection}`;
            // console.log(`🎬 COAT DEBUG: Original fade="${color}" -> Evaluated fade="${evaluatedColor}"`);
          }
          
          // Create fade color array that triggers local fade detection
          const fadeColorArray = [evaluatedColor, alpha];
          api.ink?.(fadeColorArray);
        } else {
          // Handle regular colors with alpha
          const processedColor = processArgStringTypes([color]);
          api.ink?.(...processedColor, alpha);
        }

        // Draw a full-screen box to coat the screen
        if (api.box) {
          // Get screen dimensions, defaulting to common values if not available
          const screenWidth = api.width || api.screen?.width || 256;
          const screenHeight = api.height || api.screen?.height || 256;
          // COAT DEBUG logs removed for performance
          api.box(0, 0, screenWidth, screenHeight);
        }

        // Restore previous ink state
        if (previousInkSet) {
          this.inkState = previousInk;
          this.inkStateSet = previousInkSet;
          if (previousInk && previousInk.length > 0) {
            api.ink?.(...previousInk);
          }
        } else {
          this.clearInkState();
        }
      },
      ink: (api, args) => {
        // 🚀 FAST PATH: For performance mode, handle simple numeric cases quickly
        if (this.performanceMode?.enabled && args && Array.isArray(args) &&
          args.length >= 3 && typeof args[0] === 'number' && typeof args[1] === 'number' && typeof args[2] === 'number') {
          this.inkState = [args[0], args[1], args[2]];
          this.inkStateSet = true;
          if (VERBOSE) {
            const drawingTarget = api.screen;
            let bakedIndex = -1;
            if (this.bakedLayers && drawingTarget) {
              bakedIndex = this.bakedLayers.findIndex((layer) => layer?.buffer === drawingTarget || layer?.buffer?.pixels === drawingTarget?.pixels);
            }
            console.log(`🖋️ Ink (fast path) target info: width=${drawingTarget?.width} height=${drawingTarget?.height} bakedIndex=${bakedIndex}`);
          }
          api.ink?.(args[0], args[1], args[2]);
          return;
        }

        // Handle different ink invocation patterns
        // Ensure args is always an array
        if (!args || !Array.isArray(args)) {
          args = args ? [args] : [];
        }

        // 🎨 Check if "erase" mode is being requested
        const isEraseMode = args.length >= 1 && args[0] === "erase";

        // If erase mode, set blend mode to "erase" before processing
        if (isEraseMode && api.blend) {
          if (kidlispInkLoggingEnabled()) {
            // console.log('🎨 INK: Setting blend mode to ERASE');
          }
          api.blend("erase");
          // 🧽 When erasing on a bake layer, set up an eraseMask so compositing
          // can punch through previously baked layers.
          if (this.currentBakeIndex >= 0 && this.bakes && api.setEraseTarget) {
            const bake = this.bakes[this.currentBakeIndex];
            if (bake && !bake.eraseMask) {
              bake.eraseMask = new Uint8Array(bake.width * bake.height);
            }
            if (bake?.eraseMask) {
              api.setEraseTarget(bake.eraseMask, bake.width);
            }
          }
        } else if (!isEraseMode && api.blend) {
          // Reset to normal blend mode if not erase
          // if (kidlispInkLoggingEnabled() && args.length > 0) {
          //   console.log('🎨 INK: Resetting blend mode to BLEND');
          // }
          api.blend("blend");
          // 🧽 Clear erase target when switching away from erase mode
          if (api.setEraseTarget) api.setEraseTarget(null, 0);
        }

        // Args are already evaluated by the evaluator, so we just need to flatten arrays
        // If an arg is an array (like [255, 0, 0] from red()), use it directly
        let processedArgs;
        if (args.length === 1 && Array.isArray(args[0])) {
          // Single array argument - use it as-is (RGB values)
          processedArgs = args[0];
        } else {
          // Multiple arguments or non-array - process normally
          processedArgs = processArgStringTypes(args);
          // Flatten if first element is a color array (e.g., from ...) + additional args like alpha
          if (Array.isArray(processedArgs) && processedArgs.length > 1 && Array.isArray(processedArgs[0])) {
            processedArgs = [...processedArgs[0], ...processedArgs.slice(1)];
          }
        }
        // console.log("🖋️ Ink processed args:", processedArgs);
        // console.log("🖋️ Ink api.screen dimensions:", api.screen?.width, "x", api.screen?.height);

        if (args.length === 0) {
          // Called with no arguments - set a random ink color
          const randomColor = [
            Math.floor(this.seededRandom() * 256),
            Math.floor(this.seededRandom() * 256),
            Math.floor(this.seededRandom() * 256)
          ];
          this.inkState = randomColor;
          this.inkStateSet = true;

          // Check if we should defer this command
          if (this.embeddedLayers && this.embeddedLayers.length > 0 && !this.inEmbedPhase && !this.isNestedInstance) {
            this.postEmbedCommands = this.postEmbedCommands || [];
            this.postEmbedCommands.push({
              name: 'ink',
              func: api.ink,
              args: randomColor
            });
            return;
          }

          if (VERBOSE) {
            const drawingTarget = api.screen;
            let bakedIndex = -1;
            if (this.bakedLayers && drawingTarget) {
              bakedIndex = this.bakedLayers.findIndex((layer) => layer?.buffer === drawingTarget || layer?.buffer?.pixels === drawingTarget?.pixels);
            }
            console.log(`🖋️ Ink (random) target info: width=${drawingTarget?.width} height=${drawingTarget?.height} bakedIndex=${bakedIndex}`);
          }
          api.ink?.(...randomColor);
          return;
        } else if (args.length === 1 && (args[0] === null || args[0] === undefined)) {
          // Called with null/undefined - clear the ink state  
          this.clearInkState();
          return undefined;
        } else {
          // Check for fade: symbol syntax like (ink fade:cyan-magenta)
          if (args.length === 1 && typeof args[0] === "string" && args[0].startsWith("fade:")) {
            this.inkState = [args[0]];
            this.inkStateSet = true;

            // Check if we should defer this command
            if (this.embeddedLayers && this.embeddedLayers.length > 0 && !this.inEmbedPhase && !this.isNestedInstance) {
              this.postEmbedCommands = this.postEmbedCommands || [];
              this.postEmbedCommands.push({
                name: 'ink',
                func: api.ink,
                args: [args[0]]
              });
              // Ink deferred debug log removed for performance
              return;
            }
            api.ink?.(args[0]);
            return;
          }

          // Called with color arguments - store and apply the new ink state
          // processedArgs already set above based on argument structure
          this.inkState = Array.isArray(processedArgs) ? processedArgs : [processedArgs];
          this.inkStateSet = true;

          // Check if we should defer this command
          if (this.embeddedLayers && this.embeddedLayers.length > 0 && !this.inEmbedPhase && !this.isNestedInstance) {
            this.postEmbedCommands = this.postEmbedCommands || [];
            this.postEmbedCommands.push({
              name: 'ink',
              func: api.ink,
              args: Array.isArray(processedArgs) ? processedArgs : [processedArgs]
            });
            // Ink deferred debug log removed for performance
            return;
          }
          api.ink?.(...(Array.isArray(processedArgs) ? processedArgs : [processedArgs]));
          // console.log("🖋️ Ink completed, first pixel now:", api.screen?.pixels?.[0], api.screen?.pixels?.[1], api.screen?.pixels?.[2], api.screen?.pixels?.[3]);
        }
      },
      // Fade string constructor - returns a fade string that can be used with ink
      // Usage: (fade "red" "blue") → "fade:red-blue"
      // Usage: (fade "red" "blue" "vertical") → "fade:red-blue:vertical"
      // Usage: (fade "red" "yellow" "blue" "horizontal-reverse") → "fade:red-yellow-blue:horizontal-reverse"
      fade: (api, args) => {
        if (args.length < 2) {
          return "fade:red-blue"; // Default fade if not enough args
        }

        // Check if last argument is a direction
        const lastArg = args[args.length - 1];
        const validDirections = [
          "horizontal", "horizontal-reverse",
          "vertical", "vertical-reverse",
          "diagonal", "diagonal-reverse"
        ];

        let colors, direction;
        if (typeof lastArg === "string" && validDirections.includes(lastArg)) {
          // Last argument is a named direction
          colors = processArgStringTypes(args.slice(0, -1)).join("-");
          direction = lastArg;
          return `fade:${colors}:${direction}`;
        } else if (typeof lastArg === "number") {
          // Last argument is a numeric angle - pass it directly
          colors = processArgStringTypes(args.slice(0, -1)).join("-");
          direction = lastArg.toString();
          return `fade:${colors}:${direction}`;
        } else if (args.length >= 3) {
          // Last argument might be a variable/expression - evaluate it
          colors = processArgStringTypes(args.slice(0, -1)).join("-");

          // Try to evaluate the last argument to see if it's a number
          try {
            const evaluated = typeof lastArg === "string" ? parseFloat(lastArg) : lastArg;
            if (!isNaN(evaluated)) {
              return `fade:${colors}:${evaluated}`;
            } else {
              // It's not a number, store as expression for later evaluation
              return `fade:${colors}:${JSON.stringify(lastArg)}`;
            }
          } catch (error) {
            // Fallback to storing as expression
            return `fade:${colors}:${JSON.stringify(lastArg)}`;
          }
        } else {
          // No direction specified, use default
          colors = processArgStringTypes(args).join("-");
          return `fade:${colors}`;
        }
      },
      // Dynamic timing helpers with intuitive names
      hop: (api, args, env) => {
        // Creates repeating timing expressions like "0.3s..." for color hopping
        if (args.length >= 3) {
          const seconds = this.evaluate(args[0], api, env);
          const color1 = args[1];
          const color2 = args[2];

          // Construct repeating timing expression and evaluate it directly
          const timingStr = `${seconds}s...`;
          return this.evaluate([timingStr, color1, color2], api, env);
        }
        console.error("❗ Invalid `hop`. Expected (hop seconds color1 color2).");
      },
      delay: (api, args, env) => {
        // Creates one-time timing expressions like "1s" for delayed actions
        if (args.length >= 2) {
          const seconds = this.evaluate(args[0], api, env);
          const action = args[1];

          // Construct one-time timing expression and evaluate it directly
          const timingStr = `${seconds}s`;
          return this.evaluate([timingStr, action], api, env);
        }
        console.error("❗ Invalid `delay`. Expected (delay seconds action).");
      },
      line: (api, args = []) => {
        // 🐛 DEBUG: Log AST when line is called without ink state
        if (!this.inkStateSet && kidlispInkLoggingEnabled()) {
          console.log(`${kidlispInkLogPrefix()}🐛 line called without ink!`);
          console.log(`   Current expression:`, this.currentEvaluatingExpression);
          console.log(`   AST:`, JSON.stringify(this.ast).substring(0, 200));
        }
        
        if (kidlispInkLoggingEnabled()) {
          let activeInkRaw;
          try {
            activeInkRaw = cloneValueForInkLog(api?.inkrn?.());
          } catch (err) {
            activeInkRaw = `inkrn-error:${err?.message || err}`;
          }

          const inkStateRaw = cloneValueForInkLog(this.getInkState());
          const argsRaw = Array.isArray(args)
            ? args.map((arg) => cloneValueForInkLog(arg))
            : cloneValueForInkLog(args);

          const canUseActiveInk =
            activeInkRaw !== undefined &&
            activeInkRaw !== null &&
            typeof activeInkRaw !== "string";
          const hasInkState = inkStateRaw !== undefined && inkStateRaw !== null;
          const resolvedInkRaw = hasInkState
            ? inkStateRaw
            : canUseActiveInk
            ? activeInkRaw
            : inkStateRaw;
          const resolvedInkSource = hasInkState
            ? "state"
            : canUseActiveInk
            ? "active"
            : "none";

          // console.log(
          //   `${kidlispInkLogPrefix()}🖊️ KidLisp line`,
          //   {
          //     args: formatInkLogValue(argsRaw),
          //     rawArgs: argsRaw,
          //     inkState: formatInkLogValue(resolvedInkRaw),
          //     inkStateRaw,
          //     inkResolvedFrom: resolvedInkSource,
          //     inkStateSet: this.inkStateSet,
          //     activeInk: formatInkLogValue(activeInkRaw),
          //     activeInkRaw,
          //     frame: this.frameCount,
          //     embeddedLayers: this.embeddedLayers?.length || 0,
          //     inEmbedPhase: !!this.inEmbedPhase,
          //   },
          // );
        }

        // 🎨 Use random ink color if not explicitly set
        // If KidLisp hasn't set an ink color, use a fresh random color for each draw
        const useRandomInk = !this.inkStateSet;
        if (useRandomInk) {
          // Generate a new random ink color for this draw call
          const randomColor = [
            Math.floor(this.seededRandom() * 256),
            Math.floor(this.seededRandom() * 256),
            Math.floor(this.seededRandom() * 256)
          ];
          api.ink?.(...randomColor);

          if (kidlispInkLoggingEnabled()) {
            console.log(`${kidlispInkLogPrefix()}🎨 line: Using random ink [${randomColor.join(', ')}]`);
          }
        }

        // Check if we should defer this command
        if (this.embeddedLayers && this.embeddedLayers.length > 0 && !this.inEmbedPhase && !this.isNestedInstance) {
          this.postEmbedCommands = this.postEmbedCommands || [];
          this.postEmbedCommands.push({
            name: 'line',
            func: api.line,
            args: [...args]
          });
          // Line deferred debug log removed for performance
          return;
        }

        // 🎨 Apply the stored ink state before drawing
        // This ensures that special modes like "erase" work correctly
        if (this.inkState && api.ink) {
          // if (kidlispInkLoggingEnabled() && this.inkState[0] === "erase") {
          //   console.log('🎨 LINE: Applying erase ink before drawing');
          //   console.log('🎨 LINE: inkState =', this.inkState);
          // }
          
          api.ink(...this.inkState);
          
          // Debug: check what the actual color is after applying ink
          if (kidlispInkLoggingEnabled() && this.inkState[0] === "erase") {
            // Call ink with no args to get current color
            const graphColor = api.color ? api.color() : null;
            if (Array.isArray(graphColor)) {
              // console.log('🎨 LINE: Current graph color = [', graphColor.join(', '), ']');
            } else if (graphColor) {
              // console.log('🎨 LINE: Graph color:', graphColor);
            } else {
              // console.log('🎨 LINE: Could not retrieve graph color');
            }
          }
        }

        // 🐛 DEBUG: Log drawing target before drawing
        const currentPage = api.screen;
        // Check if current screen pixels match any bake buffer pixels (page() copies properties, not object refs)
        const isBakeBuffer = this.bakes?.some(b => b.pixels === currentPage?.pixels);
        // const pixelsBefore = currentPage?.pixels ? Array.from(currentPage.pixels).filter((_, i) => i % 4 === 3 && currentPage.pixels[i] > 0).length : 0;
        // console.log(`🖊️ LINE DRAWING: args=${JSON.stringify(args)}, target=${currentPage?.width}x${currentPage?.height}, bakeIndex=${this.currentBakeIndex}, isBakeBuffer=${isBakeBuffer}, pixelsBefore=${pixelsBefore}`);
        // console.log(`🖊️ PEN/CURSOR STATE: penX=${this.penX}, penY=${this.penY}, cursorX=${this.cursorX}, cursorY=${this.cursorY}`);

        api.line(...args);
        
        // const pixelsAfter = currentPage?.pixels ? Array.from(currentPage.pixels).filter((_, i) => i % 4 === 3 && currentPage.pixels[i] > 0).length : 0;
        // console.log(`🖊️ LINE DRAWN: pixelsBefore=${pixelsBefore}, pixelsAfter=${pixelsAfter}, diff=+${pixelsAfter - pixelsBefore}`);
        
        // Also log the current buffer's pixel count
        // if (this.currentBakeIndex >= 0 && this.bakes && this.bakes[this.currentBakeIndex]) {
        //   const bakePixels = Array.from(this.bakes[this.currentBakeIndex].pixels).filter((_, i) => i % 4 === 3 && this.bakes[this.currentBakeIndex].pixels[i] > 0).length;
        //   console.log(`🍞 BAKE BUFFER ${this.currentBakeIndex} now has ${bakePixels} non-transparent pixels`);
        // }
      },
      // Batch line drawing for performance
      lines: (api, args = []) => {
        // Expects arrays of line coordinates: (lines [[x1 y1 x2 y2] [x1 y1 x2 y2] ...])
        if (args.length > 0 && Array.isArray(args[0])) {
          args[0].forEach((lineArgs) => {
            if (Array.isArray(lineArgs) && lineArgs.length >= 4) {
              api.line(...lineArgs);
            }
          });
        }
      },
      wiggle: (api, args = []) => {
        // (wiggle amount) - returns random variation ±amount/2
        const amount = args.length > 0 ? args[0] : 10;
        return (this.seededRandom() - 0.5) * amount;
      },
      box: (api, args = []) => {
        // console.log('📦 BOX called with args:', args, 'length:', args.length);
        if (Array.isArray(args) && edge(args[4]) > 1) {
          const [x, y, w, h] = nums(api, args.slice(0, 4));
          return thickPath(api, [[x, y], [x + w, y], [x + w, y + h], [x, y + h]], edge(args[4]), true);
        }
        
        // Handle non-array args
        if (!Array.isArray(args)) {
          console.warn('⚠️ box function received non-array args, converting to array');
          args = Array.isArray(args) ? args : [args];
        }

        // If no args provided, fill with undefined to trigger randomization
        if (args.length === 0) {
          args = [undefined, undefined, undefined, undefined];
        }

        // Handle undefined (?) values with contextual logic
        const processedArgs = args.map((arg, index) => {
          if (arg === undefined) {
            // Apply contextual logic based on parameter position
            switch (index) {
              case 0: // x coordinate
                return Math.floor(this.seededRandom() * (api.screen?.width || 256));
              case 1: // y coordinate  
                return Math.floor(this.seededRandom() * (api.screen?.height || 256));
              case 2: // width
                return Math.floor(this.seededRandom() * ((api.screen?.width || 256) / 4)) + 10;
              case 3: // height
                return Math.floor(this.seededRandom() * ((api.screen?.height || 256) / 4)) + 10;
              default:
                // For other parameters, use a reasonable default range
                return Math.floor(this.seededRandom() * 256);
            }
          }
          return arg;
        });

        // If no explicit mode provided and only 4 numeric args, append global fillMode
        if (processedArgs.length === 4 && processedArgs.every(a => typeof a === 'number')) {
          processedArgs.push(this.fillMode ? "fill" : "outline");
        }

        // 🎨 Use random ink color if not explicitly set
        if (!this.inkStateSet) {
          const randomColor = [
            Math.floor(this.seededRandom() * 256),
            Math.floor(this.seededRandom() * 256),
            Math.floor(this.seededRandom() * 256)
          ];
          api.ink?.(...randomColor);
        }

        const drawBox = () => {
          api.box(...processedArgs);
        };

        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, drawBox);
          return;
        }

        // Check if we should defer this command
        if (this.embeddedLayers && this.embeddedLayers.length > 0 && !this.inEmbedPhase && !this.isNestedInstance) {
          this.postEmbedCommands = this.postEmbedCommands || [];
          this.postEmbedCommands.push({
            name: 'box',
            func: api.box,
            args: [...processedArgs]
          });
          // Box deferred debug log removed for performance
          return;
        }

        drawBox();
      },
      circle: (api, args = []) => {
        if (edge(args[3]) > 1) {
          const [x, y, r] = nums(api, args.slice(0, 3)), k = Math.max(12, Math.min(48, Math.ceil(r / 2)));
          const ring = Array.from({ length: k }, (_, i) => [x + Math.cos((i / k) * 2 * Math.PI) * r, y + Math.sin((i / k) * 2 * Math.PI) * r]);
          return thickPath(api, ring, edge(args[3]), true);
        }
        // Circle function with optional mode parameter
        // Usage: (circle x y radius) - uses global fillMode
        // Usage: (circle x y radius "fill") - explicit fill
        // Usage: (circle x y radius "outline") - explicit outline
        // Usage: (circle x y radius "outline:5") - explicit outline with thickness

        // If no args provided, fill with undefined to trigger randomization
        if (args.length === 0) {
          args = [undefined, undefined, undefined];
        }

        // Handle undefined (?) values with contextual logic
        const processedCircleArgs = args.map((arg, index) => {
          if (arg === undefined) {
            switch (index) {
              case 0: // x coordinate
                return Math.floor(this.seededRandom() * (api.screen?.width || 256));
              case 1: // y coordinate
                return Math.floor(this.seededRandom() * (api.screen?.height || 256));
              case 2: // radius
                return Math.floor(this.seededRandom() * (Math.min(api.screen?.width || 256, api.screen?.height || 256) / 8)) + 5;
              default:
                return Math.floor(this.seededRandom() * 256);
            }
          }
          return arg;
        });

        // If no explicit mode provided and only 3 args, append global fillMode
        let circleArgs = [...processedCircleArgs];
        if (circleArgs.length === 3) {
          // No explicit mode - use global fillMode state
          circleArgs.push(this.fillMode);
        }
        // If args.length >= 4, explicit mode is provided, use it as-is

        // 🎨 Use random ink color if not explicitly set
        if (!this.inkStateSet) {
          const randomColor = [
            Math.floor(this.seededRandom() * 256),
            Math.floor(this.seededRandom() * 256),
            Math.floor(this.seededRandom() * 256)
          ];
          api.ink?.(...randomColor);
        }

        const drawCircle = () => {
          api.circle(...circleArgs);
        };

        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, drawCircle);
          return;
        }

        // Check if we should defer this command
        if (this.embeddedLayers && this.embeddedLayers.length > 0 && !this.inEmbedPhase && !this.isNestedInstance) {
          this.postEmbedCommands = this.postEmbedCommands || [];
          this.postEmbedCommands.push({
            name: 'circle',
            func: api.circle,
            args: [...circleArgs]
          });
          return;
        }

        drawCircle();
      },
      oval: (api, args = []) => {
        // Oval/ellipse: (oval x y rx ry) or bare (oval) for random
        if (args.length === 0) args = [undefined, undefined, undefined, undefined];
        const processedOvalArgs = args.map((arg, index) => {
          if (arg !== undefined) return arg;
          const w = api.screen?.width || 256, h = api.screen?.height || 256;
          switch (index) {
            case 0: return Math.floor(this.seededRandom() * w);
            case 1: return Math.floor(this.seededRandom() * h);
            case 2: return Math.floor(this.seededRandom() * (w / 8)) + 5;
            case 3: return Math.floor(this.seededRandom() * (h / 8)) + 5;
            default: return Math.floor(this.seededRandom() * 256);
          }
        });
        const [ox, oy, orx, ory] = processedOvalArgs;
        const mode = processedOvalArgs[4];
        const filled = (mode === undefined) ? this.fillMode : (mode !== "outline");
        if (!this.inkStateSet) {
          api.ink?.(
            Math.floor(this.seededRandom() * 256),
            Math.floor(this.seededRandom() * 256),
            Math.floor(this.seededRandom() * 256),
          );
        }
        api.oval(ox, oy, orx, ory, filled);
      },
      point: (api, args = []) => {
        // Point drawing at x, y with current ink
        // Usage: (point x y) or bare (point) for random position
        const x = args.length >= 1 ? args[0] : Math.floor(this.seededRandom() * (api.screen?.width || 128));
        const y = args.length >= 2 ? args[1] : Math.floor(this.seededRandom() * (api.screen?.height || 128));

        const drawPoint = () => {
          api.point(x, y);
        };

        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, drawPoint);
          return;
        }

        // Check if we should defer this command
        if (this.embeddedLayers && this.embeddedLayers.length > 0 && !this.inEmbedPhase && !this.isNestedInstance) {
          this.postEmbedCommands = this.postEmbedCommands || [];
          this.postEmbedCommands.push({
            name: 'point',
            func: api.point,
            args: [x, y]
          });
          return;
        }

        drawPoint();
      },
      tri: (api, args = []) => {
        if (edge(args[6]) > 1) {
          const v = nums(api, args.slice(0, 6));
          return thickPath(api, [[v[0], v[1]], [v[2], v[3]], [v[4], v[5]]], edge(args[6]), true);
        }
        // Triangle function with 6 coordinates and optional mode
        // Usage: (tri x1 y1 x2 y2 x3 y3) - uses global fillMode
        // Usage: (tri x1 y1 x2 y2 x3 y3 mode) - explicit mode override

        // If no args provided, fill with undefined to trigger randomization
        if (args.length === 0) {
          args = [undefined, undefined, undefined, undefined, undefined, undefined];
        }

        // Handle undefined (?) values with contextual logic
        const processedTriArgs = args.map((arg, index) => {
          if (arg === undefined) {
            // Even indices are x coords, odd indices are y coords
            if (index % 2 === 0) {
              return Math.floor(this.seededRandom() * (api.screen?.width || 256));
            } else {
              return Math.floor(this.seededRandom() * (api.screen?.height || 256));
            }
          }
          return arg;
        });

        // If no explicit mode provided and only 6 numeric args, append global fillMode
        let triArgs = [...processedTriArgs];
        if (triArgs.length === 6 && triArgs.every(a => typeof a === 'number')) {
          triArgs.push(this.fillMode ? "fill" : "outline");
        }

        // 🎨 Use random ink color if not explicitly set
        if (!this.inkStateSet) {
          const randomColor = [
            Math.floor(this.seededRandom() * 256),
            Math.floor(this.seededRandom() * 256),
            Math.floor(this.seededRandom() * 256)
          ];
          api.ink?.(...randomColor);
        }

        const drawTri = () => {
          api.tri(...triArgs);
        };

        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, drawTri);
          return;
        }

        // Check if we should defer this command
        if (this.embeddedLayers && this.embeddedLayers.length > 0 && !this.inEmbedPhase && !this.isNestedInstance) {
          this.postEmbedCommands = this.postEmbedCommands || [];
          this.postEmbedCommands.push({
            name: 'tri',
            func: api.tri,
            args: [...triArgs]
          });
          return;
        }

        drawTri();
      },
      flood: (api, args = []) => {
        // Flood fill at coordinates with optional color
        // Usage: (flood x y) or (flood x y color)
        if (args.length === 0) args = [undefined, undefined];
        if (args.length >= 2) {
          // Handle undefined (?) values with contextual logic for random coordinates
          let x = args[0];
          let y = args[1];

          if (x === undefined) {
            x = Math.floor(this.seededRandom() * (api.screen?.width || 256));
          }
          if (y === undefined) {
            y = Math.floor(this.seededRandom() * (api.screen?.height || 256));
          }

          const fillColor = args[2]; // Optional color, defaults to current ink

          // 🎨 Use random ink color if not explicitly set
          const useRandomInk = !this.inkStateSet && fillColor === undefined;
          if (useRandomInk) {
            // Generate a new random ink color for this draw call
            const randomColor = [
              Math.floor(this.seededRandom() * 256),
              Math.floor(this.seededRandom() * 256),
              Math.floor(this.seededRandom() * 256)
            ];
            api.ink?.(...randomColor);
          }

          const performFlood = () => {
            if (fillColor !== undefined) {
              api.flood(x, y, processArgStringTypes(fillColor));
            } else {
              api.flood(x, y); // Use current ink color
            }
          };

          if (this.suppressDrawingBeforeBake) {
            this.executePreBakeDraw(api, performFlood);
            return;
          }

          // Check if we should defer this command
          if (this.embeddedLayers && this.embeddedLayers.length > 0 && !this.inEmbedPhase && !this.isNestedInstance) {
            this.postEmbedCommands = this.postEmbedCommands || [];
            this.postEmbedCommands.push({
              name: 'flood',
              func: () => {
                performFlood();
              },
              args: [x, y, fillColor]
            });
            // Flood deferred debug log removed for performance
            return;
          }

          performFlood();
        }
      },
      shape: (api, args = []) => {
        // (shape pool): the polygon whose vertices are a pool's live slots, first
        // two fields as x and y, in rank order. A bounded point list.
        if (args.length === 1 && typeof args[0] === "string" && this.pools?.has(unquoteString(String(args[0])))) {
          const pool = this.pools.get(unquoteString(String(args[0]))), n = pool.fields.length, points = [];
          const order = pool.order && pool.order.length ? pool.order : null, limit = order ? order.length : pool.cap;
          for (let step = 0; step < limit; step++) { const slot = order ? order[step] : step; if (pool.alive[slot]) points.push(pool.data[slot * n], pool.data[slot * n + 1]); }
          if (points.length >= 6) api.shape({ points, filled: this.fillMode !== false, thickness: 1 });
          return;
        }
        // Handle shape arguments - can be flat array of coordinates or array of pairs.
        // (shape)    → random 3–6 vertex polygon
        // (shape n)  → random n-vertex polygon
        // (shape x1 y1 x2 y2 ...) → explicit polygon (any number of vertices)
        if (args.length === 0 || (args.length === 1 && typeof args[0] === 'number')) {
          const n = (args.length === 1 ? Math.max(3, Math.floor(args[0])) :
            3 + Math.floor(this.seededRandom() * 4)); // 3–6 vertices
          const w = api.screen?.width || 256, h = api.screen?.height || 256;
          // Generate random points then sort by angle from centroid — no crossing edges.
          const pts = [];
          for (let i = 0; i < n; i++) {
            pts.push([Math.floor(this.seededRandom() * w), Math.floor(this.seededRandom() * h)]);
          }
          const cx = pts.reduce((s, p) => s + p[0], 0) / n;
          const cy = pts.reduce((s, p) => s + p[1], 0) / n;
          pts.sort((a, b) => Math.atan2(a[1] - cy, a[0] - cx) - Math.atan2(b[1] - cy, b[0] - cx));
          args = pts.flat();
          if (!this.inkStateSet) {
            api.ink?.(
              Math.floor(this.seededRandom() * 256),
              Math.floor(this.seededRandom() * 256),
              Math.floor(this.seededRandom() * 256),
            );
          }
          api.shape({ points: args, filled: this.fillMode !== false, thickness: 1 });
          return;
        }

        // 🚀 FAST PATH: For performance mode with simple numeric triangles
        if (this.performanceMode?.enabled && args.length === 6 &&
          args.every(arg => typeof arg === 'number')) {
          api.shape({ points: args, filled: true, thickness: 1 });
          return;
        }

        // Check if last argument is a string indicating filled/outline
        let filled = true;
        let thickness = 1;
        let points = args;

        const lastArg = args[args.length - 1];
        if (typeof lastArg === "string") {
          const fillMode = unquoteString(lastArg);
          if (
            fillMode === "outline" ||
            fillMode === "unfilled" ||
            fillMode === "false"
          ) {
            filled = false;
            points = args.slice(0, -1); // Remove the fill mode from points
          }
          // Check for thickness specification like "outline:3"
          if (fillMode.startsWith("outline:")) {
            filled = false;
            thickness = parseInt(fillMode.split(":")[1]) || 1;
            points = args.slice(0, -1);
          }
        }

        if (!filled && thickness > 1) {
          const v = nums(api, points), pairs = [];
          for (let i = 0; i + 1 < v.length; i += 2) pairs.push([v[i], v[i + 1]]);
          return thickPath(api, pairs, thickness, true);
        }
        // Pass the arguments to the API shape function
        api.shape({ points, filled, thickness });
      },
      // (mark x y t  x y t ...) a brush stroke: a smooth curve through the
      // points, each carrying its own thickness in pixels, like pen pressure.
      mark: (api, args = []) => {
        const v = args.map((a) => (typeof a === "number" ? a : this.evaluate(a, api, this.localEnv)));
        if (v.length < 6 || v.length % 3 || v.some((n) => !Number.isFinite(n))) return;
        const P = [];
        for (let i = 0; i < v.length; i += 3) P.push([v[i], v[i + 1], Math.max(1, Math.abs(v[i + 2]))]);
        const at = (i) => P[Math.max(0, Math.min(P.length - 1, i))];
        const C = []; // the centre line: Catmull-Rom through P, width eased between
        for (let i = 0; i < P.length - 1; i++) {
          const [a, b, c, d] = [at(i - 1), at(i), at(i + 1), at(i + 2)];
          const steps = Math.max(4, Math.min(12, Math.ceil(Math.hypot(c[0] - b[0], c[1] - b[1]) / 8)));
          for (let k = 0; k < steps; k++) {
            const t = k / steps, t2 = t * t, t3 = t2 * t;
            const q = (j) => 0.5 * (2 * b[j] + (c[j] - a[j]) * t + (2 * a[j] - 5 * b[j] + 4 * c[j] - d[j]) * t2 + (3 * b[j] - a[j] - 3 * c[j] + d[j]) * t3);
            C.push([q(0), q(1), b[2] + (c[2] - b[2]) * t2 * (3 - 2 * t)]);
          }
        }
        C.push(P[P.length - 1]);
        const S = C.map((c, i) => { // both sides of the ribbon at each sample
          const p = C[Math.max(0, i - 1)], n = C[Math.min(C.length - 1, i + 1)];
          const m = Math.hypot(n[0] - p[0], n[1] - p[1]) || 1, h = c[2] / 2;
          const nx = (-(n[1] - p[1]) / m) * h, ny = ((n[0] - p[0]) / m) * h;
          return [c[0] + nx, c[1] + ny, c[0] - nx, c[1] - ny];
        });
        // Quads, not one outline: a thick mark folds over itself on the inside
        // of a bend, and an even-odd fill would punch a hole there.
        for (let i = 0; i < S.length - 1; i++) {
          const a = S[i], b = S[i + 1];
          api.shape({ points: [a[0], a[1], b[0], b[1], b[2], b[3], a[2], a[3]], filled: true, thickness: 1 });
        }
        for (const e of [C[0], C[C.length - 1]]) if (e[2] >= 3) api.circle(e[0], e[1], e[2] / 2, true);
      },
      // 🐢 Turtle Graphics
      crawl: (api, args = []) => {
        // Move turtle forward by steps (default 1)
        // Usage: (crawl) or (crawl steps)
        const steps = args.length > 0 ? args[0] : 1;
        return api.crawl?.(steps);
      },
      left: (api, args = []) => {
        // Turn turtle left by degrees (default 1)
        // Usage: (left) or (left degrees)
        const degrees = args.length > 0 ? args[0] : 1;
        return api.left?.(degrees);
      },
      right: (api, args = []) => {
        // Turn turtle right by degrees (default 1)
        // Usage: (right) or (right degrees)
        const degrees = args.length > 0 ? args[0] : 1;
        return api.right?.(degrees);
      },
      up: (api, args = []) => {
        // Lift turtle pen (stop drawing)
        // Usage: (up)
        return api.up?.();
      },
      down: (api, args = []) => {
        // Lower turtle pen (start drawing)
        // Usage: (down)
        return api.down?.();
      },
      goto: (api, args = []) => {
        // Teleport turtle to x, y (draws line if pen is down)
        // Usage: (goto x y)
        if (args.length >= 2) {
          return api.goto?.(args[0], args[1]);
        }
        return api.goto?.(); // Default to center
      },
      face: (api, args = []) => {
        // Set turtle heading to angle in degrees (default 0 = right)
        // Usage: (face) or (face angle)
        const angle = args.length > 0 ? args[0] : 0;
        return api.face?.(angle);
      },
      scroll: (api, args = []) => {
        // Request persistence for next frame to allow trails
        this.preserveLayer0NextFrame = true;

        // 🍞 Suppress scroll effect if we're before the bake point
        if (this.suppressDrawingBeforeBake) {
          if (VERBOSE) console.log("🍞 Scroll: SUPPRESSED (before bake point)");
          return;
        }

        // console.log(`📜 Scroll function called with args:`, args);

        // Handle different scroll argument formats
        let dx = 0, dy = 0;

        // If no arguments are provided, fuzz and choose a random direction (but stick to it)
        if (!args || args.length === 0) {
          // Check if we've already chosen a direction for this session
          if (!this.scrollFuzzDirection) {
            const directions = [
              [1, 0],   // scroll right
              [-1, 0],  // scroll left
              [0, 1],   // scroll down
              [0, -1]   // scroll up
            ];
            this.scrollFuzzDirection = directions[Math.floor(this.seededRandom() * directions.length)];
            // console.log(`🎲 SCROLL fuzzing: first call, randomly chose direction dx=${this.scrollFuzzDirection[0]}, dy=${this.scrollFuzzDirection[1]}`);
          }
          dx = this.scrollFuzzDirection[0];
          dy = this.scrollFuzzDirection[1];
          // console.log(`🎲 SCROLL fuzzing: using cached direction dx=${dx}, dy=${dy}`);
        }

        // NEW: Check if we have a single timing expression argument like ['2s...', 1, 0, -1]
        else if (Array.isArray(args) && args.length === 1 && Array.isArray(args[0]) &&
          args[0].length > 0 && typeof args[0][0] === 'string' && args[0][0].endsWith('...')) {
          // This is a timing expression like ['2s...', 1, 0, -1]
          // We need to evaluate it to get the current values
          const timingExpr = args[0];
          const result = this.evaluate([timingExpr], api);

          // If result is an array, use it as dx, dy
          if (Array.isArray(result) && result.length >= 2) {
            dx = parseFloat(result[0]) || 0;
            dy = parseFloat(result[1]) || 0;
          } else if (typeof result === 'number') {
            dx = result;
            dy = 0;
          } else {
            return;
          }
        }
        // Check for timing pattern arrays like [["2s...", 1, 0, -1], ["3s...", -1, 0, 1]]
        else if (Array.isArray(args) && args.length > 0 && Array.isArray(args[0])) {
          // This is a timing pattern - need to evaluate which timing phase is active

          // For now, let's see what the structure looks like and handle it properly
          const timingPhases = args;
          let activePhase = null;

          // Evaluate each timing phase to see which one should be active
          for (let i = 0; i < timingPhases.length; i++) {
            const phase = timingPhases[i];
            if (Array.isArray(phase) && phase.length > 0) {
              const timingToken = phase[0];

              // Check if this timing phase should be active
              if (typeof timingToken === 'string' && /^\d*\.?\d+[s]\.\.\.?$/.test(timingToken)) {
                // This is a timing expression - check if it should execute
                if (this.evaluateTimingExpression && this.evaluateTimingExpression(api, timingToken)) {
                  activePhase = phase;
                  break;
                } else {
                  console.log(`🖱️ SCROLL timing phase ${i} is inactive`);
                }
              }
            }
          }

          if (activePhase && activePhase.length > 1) {
            // Extract scroll values from active phase
            const values = activePhase.slice(1);
            if (values.length >= 2) {
              dx = parseFloat(values[0]) || 0;
              dy = parseFloat(values[1]) || 0;
            } else if (values.length === 1) {
              dx = parseFloat(values[0]) || 0;
              dy = 0;
            }
            console.log(`🖱️ SCROLL using active timing phase values: dx=${dx}, dy=${dy}`);
          } else {
            console.log(`🖱️ SCROLL no active timing phase found, using defaults`);
          }
        } else if (Array.isArray(args)) {
          if (args.length === 1) {
            // Single argument: scroll 0.1 -> (scroll 0.1)
            dx = parseFloat(args[0]) || 0;
            dy = 0;
          } else if (args.length === 2) {
            // Two arguments: scroll 0 1 -> (scroll 0 1)
            dx = parseFloat(args[0]) || 0;
            dy = parseFloat(args[1]) || 0;
          } else if (args.length > 2) {
            // Multiple complex arguments - extract what we can
            dx = parseFloat(args[0]) || 0;
            dy = parseFloat(args[1]) || 0;
          }
        }

        //console.log(`🖱️ SCROLL processed args: dx=${dx}, dy=${dy}`);

        // � CRITICAL FIX: When embedded layers exist, defer scroll to post-composite
        // This ensures scroll affects the ENTIRE composite (including embedded layers)
        if (this.embeddedLayers?.length > 0 && !this.inEmbedPhase && !this.isEmbeddedContext) {
          this.postCompositeCommands.push({
            name: 'scroll',
            func: () => {
              if (typeof api.scroll === 'function') {
                api.scroll(dx, dy);
              }
            },
            args: [dx, dy]
          });
          return;
        }

        // Scroll operates on the current drawing buffer (layer0 or bake layer)
        // This allows effects like scrolling accumulated content
        if (typeof api.scroll === 'function') {
          api.scroll(dx, dy);
        }

        // 🔥 When burn was called, also scroll persistent layers so the effect
        // accumulates across frames. burnedBuffer is ephemeral (recreated each
        // frame), so without this the scroll would be lost on the next frame.
        if (this.burnedBuffer) {
          this._scrollPersistentLayers(api, dx, dy);
        }
      },
      spin: (api, args = []) => {
        // Request persistence for next frame to allow trails
        this.preserveLayer0NextFrame = true;

        // 🎯 CRITICAL FIX: When embedded layers exist, defer spin to post-composite
        if (this.embeddedLayers?.length > 0 && !this.inEmbedPhase && !this.isEmbeddedContext) {
          this.postCompositeCommands.push({
            name: 'spin',
            func: () => api.spin(...args),
            args
          });
          return;
        }
        api.spin(...args);

        // 🔥 When burn was called, also spin persistent layers
        if (this.burnedBuffer) {
          this._spinPersistentLayers(api, args);
        }
      },
      resetSpin: (api, args = []) => {
        api.resetSpin();
      },
      smoothspin: (api, args = []) => {
        // Request persistence for next frame to allow trails
        this.preserveLayer0NextFrame = true;

        // 🎯 CRITICAL FIX: When embedded layers exist, defer smoothspin to post-composite
        if (this.embeddedLayers?.length > 0 && !this.inEmbedPhase && !this.isEmbeddedContext) {
          this.postCompositeCommands.push({
            name: 'smoothspin',
            func: () => api.smoothSpin(...args),
            args
          });
          return;
        }
        api.smoothSpin(...args);

        // 🔥 When burn was called, also smoothspin persistent layers
        if (this.burnedBuffer) {
          this._spinPersistentLayers(api, args, true);
        }
      },
      sort: (api, args = []) => {
        api.sort(...args);
      },
      zoom: (api, args = []) => {
        // Request persistence for next frame to allow trails
        this.preserveLayer0NextFrame = true;

        const performZoom = () => {
          api.zoom(...args);
        };

        // 🍞 If we're before the bake point, route zoom to the baked buffer instead of skipping
        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, () => {
            performZoom();
          });
          return;
        }

        // 🎯 CRITICAL FIX: When embedded layers exist, defer zoom to post-composite
        // This ensures zoom affects the ENTIRE composite (including embedded layers)
        // Not just layer0 or the burn buffer
        if (this.embeddedLayers?.length > 0 && !this.inEmbedPhase && !this.isEmbeddedContext) {
          this.postCompositeCommands.push({
            name: 'zoom',
            func: () => {
              api.zoom(...args);
            },
            args
          });
          return;
        }

        // Execute zoom immediately
        performZoom();

        // 🔥 When burn was called, also zoom persistent layers
        if (this.burnedBuffer) {
          const layers = [];
          if (this.layer0?.pixels) layers.push(this.layer0);
          if (this.bakes) {
            for (const b of this.bakes) {
              if (b?.pixels) layers.push(b);
            }
          }
          for (const buf of layers) {
            api.page(buf);
            api.zoom(...args);
          }
          api.page(this.burnedBuffer);
        }
      },
      flip: (api, args = []) => {
        // Request persistence for next frame to allow trails
        this.preserveLayer0NextFrame = true;

        const performFlip = () => {
          if (typeof api.flip === 'function') {
            api.flip(...args);
          }
        };

        // 🍞 Route flip to baked buffer before the bake point
        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, performFlip);
          return;
        }

        // 🎯 When embedded layers exist, defer flip to post-composite
        if (this.embeddedLayers?.length > 0 && !this.inEmbedPhase && !this.isEmbeddedContext) {
          this.postCompositeCommands.push({
            name: 'flip',
            func: performFlip,
            args
          });
          return;
        }

        // Execute flip immediately
        performFlip();
      },
      suck: (api, args = []) => {
        // Request persistence for next frame to allow trails
        this.preserveLayer0NextFrame = true;

        const performSuck = () => {
          api.suck(...args);
        };

        // 🍞 Route suck effect to baked buffer before the bake point
        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, performSuck);
          return;
        }

        // 🎯 CRITICAL FIX: When embedded layers exist, defer suck to post-composite
        // This ensures suck affects the ENTIRE composite (including embedded layers)
        if (this.embeddedLayers?.length > 0 && !this.inEmbedPhase && !this.isEmbeddedContext) {
          this.postCompositeCommands.push({
            name: 'suck',
            func: () => {
              api.suck(...args);
            },
            args
          });
          return;
        }

        // Execute suck immediately
        performSuck();
      },
      blur: (api, args = []) => {
        // Request persistence for next frame to allow trails
        this.preserveLayer0NextFrame = true;

        // 🍞 Suppress blur effect if we're before the bake point
        if (this.suppressDrawingBeforeBake) {
          const routed = this.runWithBakedBuffer(api, () => {
            api.blur(...args);
          });
          if (routed) {
            return;
          }
          return;
        }

        // 🎯 CRITICAL FIX: When embedded layers exist, defer blur to post-composite
        if (this.embeddedLayers?.length > 0 && !this.inEmbedPhase && !this.isEmbeddedContext) {
          this.postCompositeCommands.push({
            name: 'blur',
            func: () => api.blur(...args),
            args
          });
          return;
        }

        // Execute blur immediately on the current buffer
        api.blur(...args);
      },
      sharpen: (api, args = []) => {
        // Request persistence for next frame to allow trails
        this.preserveLayer0NextFrame = true;

        // 🍞 Suppress sharpen effect if we're before the bake point
        if (this.suppressDrawingBeforeBake) {
          const routed = this.runWithBakedBuffer(api, () => {
            api.sharpen(...args);
          });
          if (routed) {
            return;
          }
          return;
        }

        // 🎯 CRITICAL FIX: When embedded layers exist, defer sharpen to post-composite
        if (this.embeddedLayers?.length > 0 && !this.inEmbedPhase && !this.isEmbeddedContext) {
          this.postCompositeCommands.push({
            name: 'sharpen',
            func: () => api.sharpen(...args),
            args
          });
          return;
        }

        // Execute sharpen immediately on the current buffer
        api.sharpen(...args);
      },
      invert: (api, args = []) => {
        // Request persistence for next frame to allow trails
        this.preserveLayer0NextFrame = true;

        // 🍞 Suppress invert effect if we're before the bake point
        if (this.suppressDrawingBeforeBake) {
          const routed = this.runWithBakedBuffer(api, () => {
            api.invert(...args);
          });
          if (routed) {
            return;
          }
          return;
        }

        // 🎯 CRITICAL FIX: When embedded layers exist, defer invert to post-composite
        if (this.embeddedLayers?.length > 0 && !this.inEmbedPhase && !this.isEmbeddedContext) {
          this.postCompositeCommands.push({
            name: 'invert',
            func: () => api.invert(...args),
            args
          });
          return;
        }

        // Execute invert immediately on the current buffer
        api.invert(...args);
      },
      contrast: (api, args = []) => {
        // Request persistence for next frame to allow trails
        this.preserveLayer0NextFrame = true;

        const performContrast = () => {
          api.contrast(...args);
        };

        // 🍞 Route contrast adjustments to baked buffer before the bake point
        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, performContrast);
          return;
        }

        // 🎯 CRITICAL FIX: When embedded layers exist, defer contrast to post-composite
        // This ensures contrast affects the ENTIRE composite (including embedded layers)
        if (this.embeddedLayers && this.embeddedLayers.length > 0 && !this.inEmbedPhase && !this.isNestedInstance && !this.isEmbeddedContext) {
          this.postCompositeCommands = this.postCompositeCommands || [];
          this.postCompositeCommands.push({
            name: 'contrast',
            func: () => {
              performContrast();
            },
            args: args
          });
          return;
        }

        // Apply contrast immediately
        performContrast();
      },
      pan: (api, args = []) => {
        api.pan(...args);
      },
      unpan: (api, args = []) => {
        api.unpan();
      },
      // 📷 Camera rotation functions
      camrotx: (api, args = []) => {
        const rotation = args[0] || 0;
        if (api.system.defaultCam) {
          api.system.defaultCam.rotX = rotation;
        }
      },
      camroty: (api, args = []) => {
        const rotation = args[0] || 0;
        if (api.system.defaultCam) {
          api.system.defaultCam.rotY = rotation;
        }
      },
      camrotz: (api, args = []) => {
        const rotation = args[0] || 0;
        if (api.system.defaultCam) {
          api.system.defaultCam.rotZ = rotation;
        }
      },
      camrot: (api, args = []) => {
        const x = args[0] || 0;
        const y = args[1] || 0;
        const z = args[2] || 0;
        if (api.system.defaultCam) {
          api.system.defaultCam.rotX = x;
          api.system.defaultCam.rotY = y;
          api.system.defaultCam.rotZ = z;
        }
      },
      camspinx: (api, args = []) => {
        const speed = args[0] || 0;
        if (api.system.defaultCam) {
          const frameCount = this.frameCount || 0;
          api.system.defaultCam.rotX = speed * frameCount;
        }
      },
      camspiny: (api, args = []) => {
        const speed = args[0] || 0;
        if (api.system.defaultCam) {
          const frameCount = this.frameCount || 0;
          api.system.defaultCam.rotY = speed * frameCount;
        }
      },
      camspinz: (api, args = []) => {
        const speed = args[0] || 0;
        if (api.system.defaultCam) {
          const frameCount = this.frameCount || 0;
          api.system.defaultCam.rotZ = speed * frameCount;
        }
      },
      camspin: (api, args = []) => {
        const xSpeed = args[0] || 0;
        const ySpeed = args[1] || 0;
        const zSpeed = args[2] || 0;
        if (api.system.defaultCam) {
          const frameCount = this.frameCount || 0;
          api.system.defaultCam.rotX = xSpeed * frameCount;
          api.system.defaultCam.rotY = ySpeed * frameCount;
          api.system.defaultCam.rotZ = zSpeed * frameCount;
        }
      },
      mask: (api, args = []) => {
        // Convert individual args to a box object that mask() expects
        if (args.length >= 4) {
          const box = {
            x: args[0],
            y: args[1],
            width: args[2],
            height: args[3],
          };
          api.mask(box);
        }
      },
      unmask: (api, args = []) => {
        api.unmask();
      },
      steal: (api, args = []) => {
        api.steal(...args);
      },
      putback: (api, args = []) => {
        api.putback(...args);
      },
      // 🖼️ Image pasting and stamping
      // Shorthand for pasting the current user's painting
      painting: (api, args = []) => {
        // painting x y is equivalent to paste painting x y
        const processedArgs = [api.system?.painting, ...args];
        api.paste(...processedArgs);
      },
      paste: (api, args = []) => {
        // Process string arguments to remove quotes (e.g., "@handle/timestamp")
        // Special handling for first argument - support unquoted URLs and #codes
        const processedArgs = args.map((arg, index) => {
          if (
            typeof arg === "string" &&
            arg.startsWith('"') &&
            arg.endsWith('"')
          ) {
            return arg.slice(1, -1);
          }
          // Handle special 'painting' keyword to reference system.painting
          if (typeof arg === "string" && arg === "painting") {
            return api.system?.painting;
          }
          // For the first argument (image source), support unquoted URLs, paths, #codes, and @handles
          if (index === 0 && typeof arg === "string" && arg) {
            // If it's a URL (http/https), path, #code, or @handle, treat it as unquoted
            if (arg.startsWith("http://") || arg.startsWith("https://") || 
                arg.includes("/") || arg.includes("@") || arg.startsWith("#")) {
              return arg; // Return as-is for URLs, paths, #codes, and @handle/timestamp patterns
            }
          }
          return arg;
        });

        const performPaste = () => {
          api.paste(...processedArgs);
        };

        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, performPaste);
          return;
        }

        performPaste();
      },
      stamp: (api, args = []) => {
        // Process string arguments to remove quotes (e.g., "@handle/timestamp")
        // Special handling for first argument - support unquoted URLs and #codes
        const processedArgs = args.map((arg, index) => {
          if (
            typeof arg === "string" &&
            arg.startsWith('"') &&
            arg.endsWith('"')
          ) {
            return arg.slice(1, -1);
          }
          // Handle special 'painting' keyword to reference system.painting
          if (typeof arg === "string" && arg === "painting") {
            return api.system?.painting;
          }
          // For the first argument (image source), support unquoted URLs, paths, #codes, and @handles
          if (index === 0 && typeof arg === "string" && arg) {
            // If it's a URL (http/https), path, #code, or @handle, treat it as unquoted
            if (arg.startsWith("http://") || arg.startsWith("https://") ||
                arg.includes("/") || arg.includes("@") || arg.startsWith("#")) {
              return arg; // Return as-is for URLs, paths, #codes, and @handle/timestamp patterns
            }
          }
          // Evaluate expressions for non-string arguments (like math expressions)
          const result = this.evaluate(arg, api, this.localEnv);
          // Guard: if first arg evaluated to a function (e.g. builtin name
          // like "circle"), treat the raw string as an image code instead.
          if (index === 0 && typeof result === "function") {
            return typeof arg === "string" ? arg : result;
          }
          return result;
        });

        // Bail out if the image source is invalid (not a string or bitmap)
        if (processedArgs.length > 0 && typeof processedArgs[0] !== "string" &&
            (typeof processedArgs[0] !== "object" || !processedArgs[0]?.width)) {
          console.warn("⚠️ stamp: invalid image source", processedArgs[0]);
          return;
        }

        const performStamp = () => {
          api.stamp(...processedArgs);
        };

        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, performStamp);
          return;
        }

        performStamp();
      },
      // Convert args to string and remove surrounding quotes for text commands
      write: (api, args = []) => {
        const content = unquoteString(args[0]?.toString() || "");
        let x = args[1];
        let y = args[2];

        // Process x argument to handle quoted strings
        if (typeof x === "string" && x.startsWith('"') && x.endsWith('"')) {
          x = unquoteString(x);
        }

        // Process y argument to handle quoted strings
        if (typeof y === "string" && y.startsWith('"') && y.endsWith('"')) {
          y = unquoteString(y);
        }

        // A position is a number or "center". Anything else (a colour name
        // in the y slot, as in `write "hi" 1 white`) used to reach the
        // renderer as NaN and blank every frame after it, the prompt
        // included; it is dropped, so that axis is placed as if unset.
        const place = (v) => {
          if (v === undefined || v === "center") return v;
          const n = typeof v === "number" ? v : Number(v);
          return Number.isFinite(n) ? n : undefined;
        };
        x = place(x);
        y = place(y);

        // Only process background if it's not undefined - no should pass undefined for transparent bg.
        // nil / false / transparent / clear hold the slot open for a size without painting a box.
        const bgArg = args[3];
        const noBackground =
          bgArg === undefined ||
          bgArg === null ||
          bgArg === false ||
          (typeof bgArg === "string" &&
            NO_BACKGROUND_WORDS.has(unquoteString(bgArg).toLowerCase()));
        const bg = noBackground ? undefined : processArgStringTypes(bgArg);

        const size = args[4]; // 5th parameter for scale/size
        const bounds = args[5]; // 6th parameter for text bounds/wrapping

        // Build options object if we have additional parameters
        const options = {};
        if (bg !== undefined) {
          options.bg = bg;
        }
        if (bounds !== undefined) {
          options.bounds = bounds;
        }

        // Check for centering keywords
        const centerX = x === "center";
        const centerY = y === "center";

        // Build position object
        const pos = {};

        // Handle centering
        if (centerX && centerY) {
          pos.center = "xy"; // Center both x and y
        } else if (centerX) {
          pos.center = "x"; // Center only x
          pos.y = y;
        } else if (centerY) {
          pos.center = "y"; // Center only y
          pos.x = x;
        } else {
          // No centering, use explicit coordinates
          if (x !== undefined) pos.x = x;
          if (y !== undefined) pos.y = y;
        }

        if (size !== undefined) {
          pos.size = size;
        }

        const performWrite = () => {
          const scale = Number(size ?? 1);
          if (api.paste && api.text && scale > 0 && Number.isFinite(scale) && hasEmoji(content)) {
            const metrics = emojiMetrics(api.text, undefined, api.text.height(content));
            const lines = bounds > 0
              ? metrics.box(content, { x: 0, y: 0 }, bounds / scale).lines
              : content.split("\n");
            const rowHeight = metrics.rowHeight * scale;
            const top = centerY ? Math.floor((api.screen.height - rowHeight * lines.length) / 2) : y ?? 0;
            for (const [index, line] of lines.entries()) {
              const plain = stripColorCodes(line);
              const width = metrics.width(plain) * scale;
              const left = centerX ? Math.floor((api.screen.width - width) / 2) : x ?? 0;
              const rowY = top + index * rowHeight;
              if (bg !== undefined) {
                const saved = api.inkrn();
                api.ink(typeof bg === "string" ? unquoteString(bg) : bg);
                api.box(left, rowY, width, rowHeight);
                api.ink(...saved);
              }
              metrics.paint(api, line, left, rowY, undefined, false, scale);
            }
            return;
          }
          if (Object.keys(options).length > 0) {
            api.write(content, pos, options);
          } else {
            api.write(content, pos);
          }
        };

        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, performWrite);
          return;
        }

        performWrite();
      },
      // � 3D Form functions
      // 3D Objects - simple global forms
      cube: (api, args, env, colon) => {
        // Handle cubic address space: cube:0, cube:1, cube:2, etc.
        // Also support (cube 0), (cube 1), etc. when no colon syntax is used
        let cubeId;
        if (colon) {
          cubeId = colon; // From colon syntax like cube:0
        } else if (args.length > 0) {
          cubeId = String(this.evaluate(args[0], api, env)); // From argument like (cube 0)
        } else {
          cubeId = "0"; // Default to cube:0
        }

        const templateKey = `cubeTemplate_${cubeId}`;

        // Create a template cube for this ID if it doesn't exist (immutable reference)
        if (!api.system[templateKey]) {
          api.system[templateKey] = new api.Form(api.CUBEL, { pos: [0, 0, 2], rot: [0, 0, 0], scale: 1 });
        }
        return api.system[templateKey];
      },
      quad: (api) => {
        // Create a template quad if it doesn't exist (immutable reference)
        if (!api.system.quadTemplate) {
          api.system.quadTemplate = new api.Form(api.QUAD, { pos: [0, 0, -4], rot: [0, 0, 0], scale: 1 });
        }
        return api.system.quadTemplate;
      },
      // 🎭 Trans function - creates working copies and applies transformations
      // Usage: (trans cube (move 1 2 3) (scale 2) (spin 0.1 0 0) (rotate 45 0 0))
      trans: (api, args, env) => {
        if (args.length < 2) {
          console.error("❗ trans requires at least 2 arguments: form and transformation(s)");
          return;
        }

        // Get the template form (first argument)
        const templateForm = this.evaluate(args[0], api, env);
        if (!templateForm || !templateForm.vertices) {
          console.error("❗ trans: first argument must be a valid form, got:", templateForm);
          return;
        }

        // Create a working copy of the form for this frame
        const workingForm = this.createFormCopy(templateForm, api);

        // Process transformation commands with special evaluation
        for (let i = 1; i < args.length; i++) {
          const transformCmd = args[i];
          if (Array.isArray(transformCmd) && transformCmd.length > 0) {
            const [cmd, ...params] = transformCmd;

            // Evaluate ONLY the parameters, not the command itself
            const evaluatedParams = params.map(param => this.evaluate(param, api, env));

            switch (cmd) {
              case "move":
              case "pos":
                if (evaluatedParams.length >= 3) {
                  workingForm.position[0] = evaluatedParams[0] || 0;
                  workingForm.position[1] = evaluatedParams[1] || 0;
                  workingForm.position[2] = evaluatedParams[2] || 0;
                }
                break;

              case "scale":
                if (evaluatedParams.length === 1) {
                  const s = evaluatedParams[0] || 1;
                  workingForm.scale[0] = s;
                  workingForm.scale[1] = s;
                  workingForm.scale[2] = s;
                } else if (evaluatedParams.length >= 3) {
                  workingForm.scale[0] = evaluatedParams[0] || 1;
                  workingForm.scale[1] = evaluatedParams[1] || 1;
                  workingForm.scale[2] = evaluatedParams[2] || 1;
                }
                break;

              case "rotate":
                if (evaluatedParams.length >= 3) {
                  workingForm.rotation[0] = evaluatedParams[0] || 0;
                  workingForm.rotation[1] = evaluatedParams[1] || 0;
                  workingForm.rotation[2] = evaluatedParams[2] || 0;
                }
                break;

              case "spin":
                // Frame-based rotation for animation (accumulates over time)
                if (evaluatedParams.length >= 3) {
                  const frameCount = this.frameCount || 0;
                  workingForm.rotation[0] = (evaluatedParams[0] || 0) * frameCount;
                  workingForm.rotation[1] = (evaluatedParams[1] || 0) * frameCount;
                  workingForm.rotation[2] = (evaluatedParams[2] || 0) * frameCount;
                }
                break;

              default:
                console.warn(`❗ Unknown transform command: ${cmd}`);
                break;
            }
          }
        }

        // Mark as transformed for GPU
        workingForm.gpuTransformed = true;

        return workingForm;
      },
      // Render a form
      form: (api, args = []) => {
        const forms = args.filter(f => f !== undefined);
        if (forms.length > 0) {
          api.form(forms);
        }
      },
      // Simple transform function for cube
      cubespin: (api, args = []) => {
        const xSpeed = args[0] || 0;
        const ySpeed = args[1] || 0;
        const zSpeed = args[2] || 0;

        const cube = api.system.cube;
        if (cube) {
          // Just increment rotation - let the graphics system handle the rest
          cube.rotation[0] += xSpeed;
          cube.rotation[1] += ySpeed;
          cube.rotation[2] += zSpeed;
          cube.gpuTransformed = true;
        }
        return cube;
      },
      // Alternative center-spinning cube function
      cubespin2: (api, args = []) => {
        const xSpeed = args[0] || 0;
        const ySpeed = args[1] || 0;
        const zSpeed = args[2] || 0;

        const cube = api.system.cube;
        if (cube && cube.vertices) {
          // Manually rotate vertices around cube center
          const centerX = cube.position[0];
          const centerY = cube.position[1];
          const centerZ = cube.position[2];

          // Simple Y-axis rotation for now
          const rotY = ySpeed;
          const cos = Math.cos(rotY);
          const sin = Math.sin(rotY);

          cube.vertices.forEach(vertex => {
            // Translate to origin relative to cube center
            const x = vertex.pos[0] - centerX;
            const z = vertex.pos[2] - centerZ;

            // Rotate around Y-axis
            const newX = x * cos - z * sin;
            const newZ = x * sin + z * cos;

            // Translate back
            vertex.pos[0] = newX + centerX;
            vertex.pos[2] = newZ + centerZ;
          });

          cube.gpuTransformed = true;
        }
        return cube;
      },
      // Move cube to position
      cubepos: (api, args = []) => {
        const x = args[0] || 0;
        const y = args[1] || 0;
        const z = args[2] || -4;

        const cube = api.system.cube;
        if (cube) {
          cube.position[0] = x;
          cube.position[1] = y;
          cube.position[2] = z;
          cube.gpuTransformed = true;
        }
        return cube;
      },
      // Scale cube
      cubescale: (api, args = []) => {
        const scale = args[0] || 1;

        const cube = api.system.cube;
        if (cube) {
          cube.scale[0] = scale;
          cube.scale[1] = scale;
          cube.scale[2] = scale;
          cube.gpuTransformed = true;
        }
        return cube;
      },
      // Set cube rotation
      cuberot: (api, args = []) => {
        const x = args[0] || 0;
        const y = args[1] || 0;
        const z = args[2] || 0;

        const cube = api.system.cube;
        if (cube) {
          cube.rotation[0] = x;
          cube.rotation[1] = y;
          cube.rotation[2] = z;
          cube.gpuTransformed = true;
        }
        return cube;
      },
      // Global 3D objects work directly
      // Manipulate cube.position, cube.rotation, cube.scale directly from KidLisp

      // �🏷️ HUD label
      label: (api, args = []) => {
        const text = args[0] ? unquoteString(args[0].toString()) : undefined;
        const color = args[1];
        const offset = args[2];
        api.hud?.label?.(text, color, offset);
        return text;
      },
      len: (api, args = []) => {
        return args[0]?.toString().length;
      },
      // (Getters / globals).
      source: (api, args = [], env, colon) => {
        // console.log("✍️ Source:", this.ast, args, env, colon);
        let sourcedAST = [];
        if (colon) {
          if (!this.networkCache.sources[colon]) {
            this.networkCache.sources[colon] = "loading";
            fetch(`/aesthetic.computer/disks/${colon}.lisp`)
              .then((response) => response.text())
              .then((code) => {
                this.networkCache.sources[colon] = this.parse(code);
                api.needsPaint(); // 🖌️ Always require a paint after any network fetch.
              })
              .catch((error) => console.warn(error));
          } else {
            sourcedAST = this.networkCache.sources[colon];
          }
        } else {
          sourcedAST = this.ast;
        }
        return { iterable: true, data: sourcedAST };
      },
      width: (api) => {
        return api.screen.width;
      },
      w: (api) => { // Abbreviation for width
        return api.screen.width;
      },
      height: (api) => {
        return api.screen.height;
      },
      h: (api) => { // Abbreviation for height
        return api.screen.height;
      },
      // The unit: the screen's shorter side, read every frame, so `u*0.4`
      // fits any screen and follows a resize (a def'd size would not).
      u: (api) => Math.min(api.screen.width, api.screen.height),
      frame: (api) => {
        return api.paintCount || 0;
      },
      f: (api) => { // Abbreviation for frame
        return api.paintCount || 0;
      },
      clock: (api, args = []) => {
        // Polymorphic + synergistic with the `clock` piece: `(clock cdefg …)`
        // plays a melody (quotes optional, channels space-separated); bare
        // `(clock)` returns the synced AC-authority UTC ms.
        if (args.length > 0) return this.runMelody(api, args);
        this._syncClock(api);
        return this._musicTime(this._now()); // (with `tempo`, the music's own time)
      },
      // 🎚️ `(tempo r)`: r times as fast. `(tempo lo hi seconds)`: the rate sways
      // between lo and hi once every `seconds`, by itself. It moves the clock
      // melodies and `(clock)` together, the same on every screen.
      tempo: (api, args = [], env) => {
        const n = args.map((a) => numArg(api, env, a, NaN));
        const clamp = (v) => Math.max(0.1, Math.min(8, v));
        let curve = null;
        if (n.length === 0 || !Number.isFinite(n[0])) curve = null;
        else if (n.length >= 3 && Number.isFinite(n[1]) && n[2] > 0) {
          curve = { lo: clamp(Math.min(n[0], n[1])), hi: clamp(Math.max(n[0], n[1])), period: n[2] * 1000 };
        } else curve = { lo: clamp(n[0]), hi: clamp(n[0]), period: 0 };
        const key = JSON.stringify(curve);
        if (key !== this._tempoKey) {
          // Musical time jumps when the curve changes; every track starts
          // counting its onsets afresh from there.
          this._tempoKey = key;
          this._tempoEpoch = (this._tempoEpoch || 0) + 1;
          this.tempoCurve = curve;
        }
        return this._rate(this._now());
      },
      // 🎯 Performance monitoring functions (singleton behavior)
      perf: (api, args = []) => {
        // Always use singleton behavior - only execute once per module load
        const perfKey = `perf_singleton_${args.join('_')}`;

        if (this.onceExecuted.has(perfKey)) {
          return this.perf.showHUD; // Already executed, return current state
        }
        this.onceExecuted.add(perfKey);

        if (args.length === 0) {
          // Default: enable and show HUD
          this.startPerformanceMonitoring();
          return true;
        } else if (args[0] === "start" || args[0] === "on") {
          this.startPerformanceMonitoring();
          return true;
        } else if (args[0] === "stop" || args[0] === "off") {
          this.stopPerformanceMonitoring();
          return false;
        } else if (args[0] === "toggle") {
          return this.togglePerformanceHUD();
        }
        return this.perf.enabled;
      },
      fps: (api, args) => {
        // 🔒 If fps was forced via colon param (e.g., $noc:24), ignore (fps N) calls
        if (this.forcedFps !== null) return this.forcedFps;
        const isPackMode =
          (typeof window !== "undefined" && window.acPACK_MODE) ||
          (typeof globalThis !== "undefined" && globalThis.acPACK_MODE);
        if (args.length > 0) {
          const parsed = parseFloat(args[0]);
          if (!isNaN(parsed)) {
            if (parsed > 0) {
              const targetFps = parsed;
              this.targetFps = targetFps;
              if (api && typeof api.fps === "function") {
                api.fps(targetFps);
              }
              if (api && api.system) {
                api.system.kidlispFps = targetFps;
              }
              if (typeof window !== 'undefined') {
                window.currentKidlispFps = targetFps;
                if (!window.kidlispFpsTimeline) {
                  window.kidlispFpsTimeline = [];
                }
                const timestamp = performance.now();
                window.kidlispFpsTimeline.push({
                  timestamp,
                  fps: targetFps,
                });
                if (window.currentRecordingOptions) {
                  window.currentRecordingOptions.kidlispFps = targetFps;
                  window.currentRecordingOptions.kidlispFpsTimeline = window.kidlispFpsTimeline;
                  if (!isPackMode) {
                    console.log(`🎬 Updated recording options with KidLisp FPS: ${targetFps} at ${timestamp.toFixed(2)}ms`);
                  }
                }
              }
              if (this._lastLoggedFps !== targetFps && !isPackMode) {
                console.log(`🎬 KidLisp FPS set to: ${targetFps} at ${(typeof window !== 'undefined' ? performance.now() : 0).toFixed(2)}ms`);
                this._lastLoggedFps = targetFps;
              }
              return targetFps;
            }

            // parsed is zero or negative: treat as reset to default
            this.targetFps = null;
            if (api && typeof api.fps === "function") {
              api.fps(null);
            }
            if (api && api.system) {
              api.system.kidlispFps = null;
            }
            if (typeof window !== 'undefined') {
              window.currentKidlispFps = null;
              if (!window.kidlispFpsTimeline) {
                window.kidlispFpsTimeline = [];
              }
              const timestamp = performance.now();
              window.kidlispFpsTimeline.push({
                timestamp,
                fps: null,
              });
              if (window.currentRecordingOptions) {
                window.currentRecordingOptions.kidlispFps = null;
                window.currentRecordingOptions.kidlispFpsTimeline = window.kidlispFpsTimeline;
                if (!isPackMode) {
                  console.log(`🎬 Reset recording KidLisp FPS override at ${timestamp.toFixed(2)}ms`);
                }
              }
            }
            if (this._lastLoggedFps !== null && !isPackMode) {
              console.log(`🎬 KidLisp FPS reset to default at ${(typeof window !== 'undefined' ? performance.now() : 0).toFixed(2)}ms`);
              this._lastLoggedFps = null;
            }
            return 60;
          }
        }
        return this.targetFps || 60; // Default to 60 FPS if no fps was set
      },
      // 🎯 Auto-density: automatic pixel density scaling based on FPS
      // Usage: (auto-density) - enable with defaults
      //        (auto-density on) - enable
      //        (auto-density off) - disable
      //        (auto-density 30 55) - enable with min/max FPS targets
      //        (auto-density status) - get current status
      "auto-density": (api, args) => {
        if (args.length === 0 || args[0] === "on" || args[0] === true) {
          this.enableAutoDensity();
          return true;
        } else if (args[0] === "off" || args[0] === false) {
          this.disableAutoDensity();
          return false;
        } else if (args[0] === "status") {
          return this.getAutoDensityStatus();
        } else if (typeof args[0] === "number") {
          // (auto-density minFps) or (auto-density minFps maxFps)
          const options = {
            targetFpsMin: args[0],
          };
          if (args.length > 1 && typeof args[1] === "number") {
            options.targetFpsMax = args[1];
          }
          this.enableAutoDensity(options);
          return true;
        }
        return this.autoDensity.enabled;
      },
      // Alias for auto-density
      "scale": (api, args) => {
        return this.globalEnv["auto-density"](api, args);
      },
      // 🔄 Repeat function (highly optimized)
      repeat: (api, args, env) => {
        perfStart("repeat-setup");
        if (args.length < 2) {
          console.error(
            "❗ repeat requires at least 2 arguments: count and expression(s)",
          );
          return undefined;
        }

        // Evaluate the count argument in case it's a variable or expression
        const countValue = this.evaluate(args[0], api, env);
        const count = Number(countValue);
        if (isNaN(count) || count < 0) {
          console.error(
            "❗ repeat count must be a non-negative number, got:",
            countValue,
          );
          return undefined;
        }

        // 🚨 SAFETY: Prevent performance-killing massive repeat loops
        if (count > 10000) {
          console.error(
            `❗ repeat count ${count} exceeds safety limit of 10,000. Use smaller counts or timing expressions.`,
          );
          return undefined;
        }
        // Fast drawing loops and nested repeats share the frame's work ledger.
        this.execution?.consume(["repeat"], Math.ceil(count));
        perfEnd("repeat-setup");

        let result;

        // Check if we have an iterator variable (3+ args with 2nd arg being a string)
        if (args.length >= 3 && typeof args[1] === "string") {
          perfStart("repeat-with-iterator");
          const iteratorVar = args[1];
          const expressions = args.slice(2);

          // Fast path optimization: Check if this is a simple drawing pattern
          // like: (repeat count i (ink ...) (box ...)) or text rendering patterns
          if (
            expressions.length === 2 &&
            Array.isArray(expressions[0]) &&
            expressions[0][0] === "ink" &&
            Array.isArray(expressions[1]) &&
            expressions[1][0] === "box"
          ) {
            perfStart("fast-draw-loop");
            // Optimized fast path for ink+box patterns
            const inkExpr = expressions[0];
            const boxExpr = expressions[1];

            // OPTIMIZATION 1: Pre-resolve color palette to avoid repeated parsing
            let paletteColors = null;
            let sequenceKey = null;
            let resolvedColors = null;

            if (
              inkExpr.length === 2 &&
              Array.isArray(inkExpr[1]) &&
              inkExpr[1][0] === "..."
            ) {
              paletteColors = inkExpr[1].slice(1); // Extract palette colors
              sequenceKey = JSON.stringify(paletteColors);

              // Pre-resolve colors to RGB values
              resolvedColors = paletteColors.map((colorName) => {
                // Use the API's color resolution if available
                if (api.help?.color) {
                  return api.help.color(colorName);
                }
                return colorName; // Fallback to string
              });

              // Initialize sequence counter if needed
              if (!this.sequenceCounters) {
                this.sequenceCounters = new Map();
              }
              if (!this.sequenceCounters.has(sequenceKey)) {
                this.sequenceCounters.set(sequenceKey, 0);
              }
            }

            // OPTIMIZATION 2: Pre-analyze box arguments for constant vs variable parts
            const boxArgs = boxExpr.slice(1);
            const analyzedBoxArgs = boxArgs.map((arg) => {
              if (
                Array.isArray(arg) &&
                arg.length === 3 &&
                arg[0] === "*" &&
                arg[1] === iteratorVar
              ) {
                // This is i*multiplier pattern
                return { type: "iterator_multiply", multiplier: arg[2] };
              } else if (this.containsVariable(arg, iteratorVar)) {
                return { type: "variable", expr: arg };
              } else {
                // Pre-evaluate constant expressions
                return {
                  type: "constant",
                  value: this.evaluate(arg, api, { ...this.localEnv, ...env }),
                };
              }
            });

            const prevLocalEnv = this.localEnv;

            // Set up minimal environment
            this.localEnvLevel += 1;
            if (!this.localEnvStore[this.localEnvLevel]) {
              this.localEnvStore[this.localEnvLevel] = Object.create(null);
            }
            const loopEnv = this.localEnvStore[this.localEnvLevel];

            // Copy environment efficiently
            for (const key in this.localEnv) {
              loopEnv[key] = this.localEnv[key];
            }
            for (const key in env) {
              loopEnv[key] = env[key];
            }
            this.localEnv = loopEnv;

            // OPTIMIZATION 3: Ultra-fast hot loop with pre-computed values
            for (let i = 0; i < count; i++) {
              if (loopDeadlineAt && pastLoopDeadline()) break;
              loopEnv[iteratorVar] = i;

              // OPTIMIZATION 4: Direct color application without evaluation overhead
              if (resolvedColors) {
                const currentIndex = this.sequenceCounters.get(sequenceKey);
                const nextIndex = (currentIndex + 1) % resolvedColors.length;
                this.sequenceCounters.set(sequenceKey, nextIndex);
                const color = resolvedColors[currentIndex];

                // Direct color application
                if (typeof color === "object" && color.r !== undefined) {
                  // Pre-resolved RGB
                  api.ink(color.r, color.g, color.b, color.a || 255);
                } else {
                  api.ink(color);
                }
              } else {
                // Fallback to regular evaluation
                this.evaluate(inkExpr, api, this.localEnv);
              }

              // OPTIMIZATION 5: Fast box evaluation with pre-computed args
              const evaluatedBoxArgs = analyzedBoxArgs.map((arg) => {
                switch (arg.type) {
                  case "iterator_multiply":
                    return i * arg.multiplier; // Direct multiplication, no evaluation
                  case "constant":
                    return arg.value; // Pre-computed constant
                  case "variable":
                    return this.evaluate(arg.expr, api, this.localEnv);
                  default:
                    return 0;
                }
              });

              // Direct API call with minimal overhead
              api.box(...evaluatedBoxArgs);
            }

            this.localEnvLevel -= 1;
            this.localEnv = prevLocalEnv;
            perfEnd("fast-draw-loop");
            perfEnd("repeat-with-iterator");
            return result;
          }

          // 🚀 ULTRA-FAST TEXT RENDERING OPTIMIZATION
          // Detect pattern: (repeat count i (ink (choose ...)) (write (choose ...) (mod ...) (mod ...)))
          if (
            expressions.length === 2 &&
            Array.isArray(expressions[0]) &&
            expressions[0][0] === "ink" &&
            Array.isArray(expressions[1]) &&
            expressions[1][0] === "write"
          ) {
            perfStart("fast-text-loop");
            const inkExpr = expressions[0];
            const writeExpr = expressions[1];

            // Check if ink uses choose for colors
            let colorChoices = null;
            if (
              inkExpr.length === 2 &&
              Array.isArray(inkExpr[1]) &&
              inkExpr[1][0] === "choose"
            ) {
              colorChoices = inkExpr[1].slice(1); // Extract color choices
            }

            // Check if write uses choose for text
            let textChoices = null;
            if (
              writeExpr.length >= 2 &&
              Array.isArray(writeExpr[1]) &&
              writeExpr[1][0] === "choose"
            ) {
              textChoices = writeExpr[1].slice(1); // Extract text choices
            }

            // Pre-setup environment
            const prevLocalEnv = this.localEnv;
            this.localEnvLevel += 1;
            if (!this.localEnvStore[this.localEnvLevel]) {
              this.localEnvStore[this.localEnvLevel] = Object.create(null);
            }
            const loopEnv = this.localEnvStore[this.localEnvLevel];

            // Copy environment efficiently
            for (const key in this.localEnv) {
              loopEnv[key] = this.localEnv[key];
            }
            for (const key in env) {
              loopEnv[key] = env[key];
            }
            this.localEnv = loopEnv;

            // Ultra-fast text rendering loop
            for (let i = 0; i < count; i++) {
              if (loopDeadlineAt && pastLoopDeadline()) break;
              loopEnv[iteratorVar] = i;

              // Fast color selection
              if (colorChoices) {
                const colorIndex = Math.floor(this.seededRandom() * colorChoices.length);
                api.ink?.(colorChoices[colorIndex]);
              } else {
                this.evaluate(inkExpr, api, this.localEnv);
              }

              // Fast text and position evaluation
              let text, x, y;
              if (textChoices) {
                const textIndex = Math.floor(this.seededRandom() * textChoices.length);
                text = textChoices[textIndex];
              } else {
                text = this.fastEval(writeExpr[1], api, this.localEnv);
              }

              // Optimize position calculations using fastEval
              if (writeExpr.length >= 4) {
                x = this.fastEval(writeExpr[2], api, this.localEnv);
                y = this.fastEval(writeExpr[3], api, this.localEnv);
              } else {
                x = 0;
                y = 0;
              }

              // Direct write call with minimal overhead
              api.write?.(text, x, y);
            }

            this.localEnvLevel -= 1;
            this.localEnv = prevLocalEnv;
            perfEnd("fast-text-loop");
            perfEnd("repeat-with-iterator");
            return result;
          }

          // OPTIMIZED: Standard loop with pre-evaluation and environment reuse
          const baseEnv = { ...this.localEnv, ...env };
          const prevLocalEnv = this.localEnv;

          // CORE OPTIMIZATION: Pre-analyze expressions for iterator dependency.
          // A form that reads a name the body defines is iteration-bound too,
          // or it would be hoisted before that name exists (fia.lisp, 2026-10-10).
          // Only a pure form (arithmetic over values) may be hoisted: anything
          // that draws, spawns, defines, plays or calls a piece function runs
          // every turn of the loop, whether or not it names the iterator.
          const PURE = new Set(["+", "-", "*", "/", "%", "mod", "mul", "max", "min", "sin", "cos", "tan", "abs", "sqrt", "floor", "ceil", "round", "exp", "pow", "sign", "atan2", "hypot", "clamp", "width", "height", "w", "h", "u", "frame", "f", "penx", "peny", "down", ">", "<", "=", ">=", "<=", "not"]);
          const definedInBody = [];
          const collectDefs = (form) => { if (!Array.isArray(form)) return; if ((form[0] === "def" || form[0] === "now") && typeof form[1] === "string") definedInBody.push(form[1]); form.forEach(collectDefs); };
          expressions.forEach(collectDefs);
          const pure = (form) => !Array.isArray(form) || (PURE.has(form[0]) && form.slice(1).every(pure));
          const expressionAnalysis = expressions.map((expr) => {
            const containsIterator = this.containsVariable
              ? !pure(expr) || this.containsVariable(expr, iteratorVar) || definedInBody.some((name) => this.containsVariable(expr, name))
              : true;
            return { expr, containsIterator };
          });

          // CORE OPTIMIZATION: Pre-evaluate iterator-independent expressions
          const invariantResults = new Map();
          expressionAnalysis.forEach((analysis, index) => {
            if (!analysis.containsIterator) {
              invariantResults.set(
                index,
                this.evaluate(analysis.expr, api, baseEnv),
              );
            }
          });

          // Create reusable environment object
          this.localEnvLevel += 1;
          if (!this.localEnvStore[this.localEnvLevel]) {
            this.localEnvStore[this.localEnvLevel] = Object.create(null); // Faster than {}
          }

          // CORE OPTIMIZATION: Reuse environment object, direct property assignment
          const loopEnv = this.localEnvStore[this.localEnvLevel];
          // Clear previous properties more efficiently
          for (const key in loopEnv) {
            delete loopEnv[key];
          }
          // Copy base environment properties directly
          for (const key in baseEnv) {
            loopEnv[key] = baseEnv[key];
          }
          this.localEnv = loopEnv;

          for (let i = 0; i < count; i++) {
            if (loopDeadlineAt && pastLoopDeadline()) break;
            // CORE OPTIMIZATION: Direct assignment instead of environment spread
            loopEnv[iteratorVar] = i;

            // Execute expressions with optimized evaluation
            expressionAnalysis.forEach((analysis, index) => {
              if (invariantResults.has(index)) {
                result = invariantResults.get(index);
              } else {
                result = this.evaluate(analysis.expr, api, this.localEnv);
              }
            });
          }

          // Restore previous environment
          this.localEnvLevel -= 1;
          this.localEnv = prevLocalEnv;
          perfEnd("repeat-with-iterator");
        } else {
          // Original behavior - no iterator variable
          const expressions = args.slice(1);
          for (let i = 0; i < count; i++) {
            if (loopDeadlineAt && pastLoopDeadline()) break;
            for (const expr of expressions) {
              result = this.evaluate(expr, api, env);
            }
          }
        }

        return result;
      },
      // Abbreviation for repeat
      rep: (api, args, env) => {
        return this.getGlobalEnv().repeat(api, args, env);
      },
      // Alias for repeat - "bunching together" code clods
      bunch: (api, args, env) => {
        return this.getGlobalEnv().repeat(api, args, env);
      },
      // 🎲 Random selection (optimized with caching for performance)
      choose: (api, args = []) => {
        if (args.length === 0) return undefined;

        // 🚀 PERFORMANCE: Cache small choice sets to avoid repeated array access
        if (args.length <= 8) {
          const cacheKey = JSON.stringify(args);
          if (!this.choiceCache) this.choiceCache = new Map();

          let cachedArgs = this.choiceCache.get(cacheKey);
          if (!cachedArgs) {
            cachedArgs = [...args]; // Copy args for caching
            this.choiceCache.set(cacheKey, cachedArgs);

            // Limit cache size to prevent memory bloat
            if (this.choiceCache.size > 100) {
              const firstKey = this.choiceCache.keys().next().value;
              this.choiceCache.delete(firstKey);
            }
          }

          // Fast random selection from cached args using isolated random
          const randomIndex = Math.floor(this.seededRandom() * cachedArgs.length);
          return cachedArgs[randomIndex];
        }

        // Use the help.choose function from the common API if available
        if (api.help?.choose) {
          return api.help.choose(...args);
        }
        // Fallback to simple random selection using isolated random
        const randomIndex = Math.floor(this.seededRandom() * args.length);
        return args[randomIndex];
      },
      // 🎲 Random selection (alias)
      "?": (api, args = []) => {
        // If arguments provided, choose randomly from them
        if (args.length > 0) {
          // Use the help.choose function from the common API if available
          if (api.help?.choose) {
            return api.help.choose(...args);
          }
          // Fallback to simple random selection from arguments using isolated random
          const randomIndex = Math.floor(this.seededRandom() * args.length);
          return args[randomIndex];
        }

        // If no arguments, return undefined (like JavaScript undefined)
        // Functions can detect this and apply their own contextual logic
        console.log("🎲 ? called with no arguments, returning undefined");
        return undefined;
      },
      // 🔄 Sequential selection (cycles through arguments in order)
      "...": (api, args = [], env) => {
        if (args.length === 0) return undefined;

        // Create a stable sequence key based on argument values
        const sequenceKey = JSON.stringify(args);

        // Initialize sequence counters if needed
        if (!this.sequenceCounters) {
          this.sequenceCounters = new Map();
        }

        // Initialize counter for this specific argument combination
        if (!this.sequenceCounters.has(sequenceKey)) {
          this.sequenceCounters.set(sequenceKey, 0);
        }

        // Get current index and increment for next call
        const currentIndex = this.sequenceCounters.get(sequenceKey);
        const nextIndex = (currentIndex + 1) % args.length;
        this.sequenceCounters.set(sequenceKey, nextIndex);

        return args[currentIndex];
      },
      // 🔄 Sequential selection (alias with two dots)
      "..": (api, args = [], env) => {
        // Delegate to the three-dot version
        return this.getGlobalEnv()["..."](api, args, env);
      },
      // 🔈 Voices — the same physical models the JS pads use (lib/pads.mjs), said
      // in Lisp. `overtone` below is a bare square wave; these have bodies.
      //
      //   (pluck c4)          a struck string
      //   (bell e5 0.3)       shimmering, long tail    — second arg is volume
      //   (sub a1)            warm low end
      //   (flute g4)          breathy waveguide lead
      //   (hat)               a closed hi-hat tick
      //   (voice harp c4 0.4 -0.5)   any type, volume, pan
      //
      // A note is what you'd say out loud — c4, e5, a1 — because a language you
      // can't say out loud is a language nobody writes music in.
      // Sound is a boundary: `synth` isn't there on the first frames, and a voice
      // that throws takes the whole evaluation down with it. A pad with no audio
      // yet should draw silently, not die.
      //
      // The NOTE arrives unevaluated (these heads are in the no-eval list), because
      // `c4` is ALREADY a color in KidLisp — it evaluates to [0,255,0], and a synth
      // handed a green triple says "Note not found in the list". In a voice call a
      // note is a note; nothing else gets to claim that name. Every OTHER argument
      // is evaluated by hand, so volume and pan can still be expressions.
      pluck: (api, args = [], env) =>
        api.sound?.synth &&
        voices.pluck(api.sound.synth, note(args[0], "c4"), {
          volume: numArg(api, env, args[1], 0.5),
          pan: numArg(api, env, args[2], 0),
        }),
      bell: (api, args = [], env) =>
        api.sound?.synth &&
        voices.bell(api.sound.synth, note(args[0], "e5"), {
          volume: numArg(api, env, args[1], 0.4),
          pan: numArg(api, env, args[2], 0),
        }),
      sub: (api, args = [], env) =>
        api.sound?.synth &&
        voices.sub(api.sound.synth, note(args[0], "a1"), {
          volume: numArg(api, env, args[1], 0.5),
          pan: numArg(api, env, args[2], 0),
        }),
      flute: (api, args = [], env) =>
        api.sound?.synth &&
        voices.flute(api.sound.synth, note(args[0], "g4"), {
          volume: numArg(api, env, args[1], 0.3),
          pan: numArg(api, env, args[2], 0),
        }),
      hat: (api, args = [], env) =>
        api.sound?.synth &&
        voices.hat(api.sound.synth, {
          volume: numArg(api, env, args[0], 0.14),
          pan: numArg(api, env, args[1], 0),
        }),

      // The whole synth, for when a named voice isn't the one you hear.
      //   (voice sine c4 0.4 0 1.2)  → type, note, volume, pan, beats
      voice: (api, args = [], env) => {
        const synth = api.sound?.synth;
        if (!synth) return;
        return synth({
          type: unquoteString(String(args[0] ?? "sine")),
          tone: note(args[1], "c4"),
          volume: numArg(api, env, args[2], 0.4),
          pan: numArg(api, env, args[3], 0),
          beats: numArg(api, env, args[4], 0.6),
          attack: numArg(api, env, args[5], 0.01),
          decay: numArg(api, env, args[6], 0.6),
        });
      },

      // 🔈 Sound
      overtone: (api, args = []) => {
        // console.log("Synth at:", args);
        let tone;
        if (args[0] === undefined) {
          tone = 440;
        } else {
          tone = (args[0] * args[1]) / args[2];
        }
        return api.sound.synth({
          type: "square",
          tone,
          // beats: 0.1,
          duration: Infinity,
          attack: 0.01,
          decay: 0.5,
          volume: 0.15,
        });
      },
      rainbow: (api) => {
        return "rainbow"; // Return string marker for rainbow pattern (not the color array)
      },
      zebra: (api) => {
        return "zebra"; // Return string marker for zebra pattern (not the color array)
      },
      // 🎨 Noise generation
      noise: (api, args = []) => {
        const variant = args.length > 0 ? unquoteString(args[0]) : null;
        if (variant === "digitpain") {
          api.noise16DIGITPAIN?.();
        } else if (variant === "aesthetic") {
          api.noise16Aesthetic?.();
        } else if (variant === "sotce") {
          api.noise16Sotce?.();
        } else {
          // Default to basic noise16
          api.noise16?.();
        }
      },
      // 🔧 Debug function
      debug: (api, args = []) => {
        if (isKidlispConsoleEnabled()) {
          postKidlispConsole("log", `🔧 DEBUG: ${formatConsoleArgs(args)}`, { kind: "debug" });
        }
        console.log("🔧 DEBUG:", args);
        return "debug called";
      },
      log: (api, args = []) => {
        // console.clear(); // Commented out to preserve debug logs
        if (isKidlispConsoleEnabled()) {
          postKidlispConsole("log", `📝 LOG: ${formatConsoleArgs(args)}`, { kind: "log" });
        }
        console.log("📝 LOG:", ...args);
        return args[0];
      },
      // 💾 Cache function - loads cached KidLisp code using nanoid
      // Usage: (cache abc123XY) or (cache $abc123XY) loads cached code
      cache: (api, args = []) => {
        if (args.length === 0) {
          console.warn("❗ cache function requires a nanoid argument");
          return undefined;
        }

        let cacheId = unquoteString(args[0].toString());

        // Strip $ prefix if present (allow both $OrqM and OrqM formats)
        if (cacheId.startsWith("$")) {
          cacheId = cacheId.slice(1);
        }

        // Simple validation - just check it's not empty and alphanumeric
        if (!cacheId || !/^[0-9A-Za-z]+$/.test(cacheId)) {
          console.warn("❗ Invalid cache code:", cacheId);
          return cacheId; // Return as-is if not valid
        }

        // Return a promise that fetches and evaluates the cached code
        return getCachedCodeMultiLevel(cacheId).then(source => {
          if (source) {
            // Parse and evaluate the cached source
            const parsed = this.parse(source);
            return this.evaluate(parsed, api, this.localEnv);
          } else {
            // Silent fallback - no need to warn about missing cache
            return undefined;
          }
        }).catch(error => {
          console.error("❌ Error loading cached code:", cacheId, error);
          return undefined;
        });
      },
      // 🚫 Disable wrapper - ignores wrapped expressions
      no: (api, args = []) => {
        // Always return JavaScript undefined, regardless of arguments
        // This effectively disables/comments out the expression and passes undefined to callers
        return undefined;
      },
      // ✅ Enable wrapper - passthrough that evaluates wrapped expressions
      yes: (api, args = []) => {
        // Evaluate and return the first argument (passthrough behavior)
        // This allows easy toggling between no/yes during development
        if (args.length === 0) return undefined;
        return this.evaluate(args[0], api, this.localEnv);
      },
      // 🎤 Microphone (function version for backward compatibility and explicit control)
      mic: (api, args = []) => {
        // Trigger connection attempt when function is called
        this.requestMicrophoneConnection(api);
        
        // Return the current mic global value (updated in sim())
        return this.globalDef.mic;
      },
      // 🔊 Real-time audio amplitude from speakers/system audio
      amplitude: (api, args = []) => {
        let amplitudeValue = 0;

        // Access speaker amplitude from the sound API like clock.mjs does
        if (api.sound?.speaker?.amplitudes?.left !== undefined) {
          amplitudeValue = api.sound.speaker.amplitudes.left;
        }
        // Fallback: check for right channel if left is not available
        else if (api.sound?.speaker?.amplitudes?.right !== undefined) {
          amplitudeValue = api.sound.speaker.amplitudes.right;
        }

        return amplitudeValue;
      },
      speak: (api, args = [], env) => {
        const [glyph, mood, tag, note, seconds] = args;
        return this.voiceGlyph(api, env, glyph, mood, tag, note, seconds);
      },
      sing: (api, args = [], env) => {
        const [glyph, note, seconds, mood, tag] = args;
        if (note !== undefined) return this.voiceGlyph(api, env, glyph, mood, tag, note, seconds);
      },
      // 🎵 Melody - plays a sequence of notes in a loop
      melody: (api, args = []) => this.runMelody(api, args),
      // 🔊 Speaker - returns whether sound is enabled
      speaker: (api) => {
        // PERFORMANCE: Ultra-fast implementation with minimal logic
        return api.sound?.enabled?.() || false;
        // Cache speaker result across multiple frames to avoid expensive repeated calls
        if (!this.speakerCache) this.speakerCache = { result: null, timestamp: 0 };

        const now = performance.now();
        // Use cached result if it's less than 2000ms old (ultra-aggressive caching)
        if (this.speakerCache.result !== null && (now - this.speakerCache.timestamp) < 2000) {
          return this.speakerCache.result;
        }

        const soundEnabled = api.sound?.enabled?.() || false;
        // console.log("🔈 SPEAKER: First call this frame, sound enabled:", soundEnabled);

        // Cache the result
        this.speakerCache.result = soundEnabled;
        this.speakerCache.timestamp = now;

        return soundEnabled;
      },

      // 🎨 Backdrop - shorthand for (once (wipe color)) to set background once
      backdrop: (api, args = []) => {
        const performBackdrop = () => {
          if (args.length === 0) {
            console.error("❗ Invalid `backdrop`. Requires at least one color argument.");
            return;
          }

          // Create a unique key for this backdrop call based on its arguments
          const backdropKey = "backdrop_" + JSON.stringify(args);

          // Only execute if this exact backdrop hasn't been executed before
          if (!this.onceExecuted.has(backdropKey)) {
            this.onceExecuted.add(backdropKey);

            // Call wipe with the provided arguments
            if (api.wipe) {
              if (args.length === 1) {
                return api.wipe(this.evaluate(args[0], api, this.localEnv));
              } else if (args.length === 3) {
                // RGB values
                return api.wipe(
                  this.evaluate(args[0], api, this.localEnv),
                  this.evaluate(args[1], api, this.localEnv),
                  this.evaluate(args[2], api, this.localEnv)
                );
              } else if (args.length === 4) {
                // RGBA values
                return api.wipe(
                  this.evaluate(args[0], api, this.localEnv),
                  this.evaluate(args[1], api, this.localEnv),
                  this.evaluate(args[2], api, this.localEnv),
                  this.evaluate(args[3], api, this.localEnv)
                );
              }
            }
          }

          return undefined;
        };

        if (this.suppressDrawingBeforeBake) {
          this.executePreBakeDraw(api, performBackdrop);
          return;
        }

        return performBackdrop();
      },

      // Programmatically add all CSS color constants to the global environment.
      ...Object.keys(cssColors).reduce((acc, colorName) => {
        acc[colorName] = () => cssColors[colorName];
        return acc;
      }, {}),

      // Add static color codes (c0, c1, c2, etc.) using standardized mapping
      ...Object.keys(staticColorMap).reduce((acc, index) => {
        acc[`c${index}`] = () => staticColorMap[index];
        return acc;
      }, {}),

      // Add palette codes (p0, p1, etc.)
      p0: () => "rainbow",
      p1: () => "zebra",

      // 🍞 Bake function - creates a new painting buffer for subsequent drawing
      // Like: bakes[index] || painting(screen.width, screen.height, (api) => {...})
      bake: (api, args = []) => {
        // 🧽 Clear erase target on layer transition
        if (api.setEraseTarget) api.setEraseTarget(null, 0);

        // 🎯 EMBEDDED CONTEXT: In embedded contexts, bake is a no-op since there's
        // no layer compositing infrastructure. Just continue drawing to current buffer.
        if (this.isEmbeddedContext) {
          return 0;
        }
        
        // Initialize bakes array and index if not present
        if (!this.bakes) {
          this.bakes = [];
          this.currentBakeIndex = -1;
        }
        
        // Increment to next bake layer
        this.currentBakeIndex++;
        
        // Get display screen dimensions (not api.screen which could be pointing to a buffer)
        // Use the saved displayBuffer dimensions to ensure consistency
        const width = this.displayBuffer?.width || api.screen?.width || 256;
        const height = this.displayBuffer?.height || api.screen?.height || 256;
        
        // Reuse existing bake buffer if it exists and matches dimensions
        if (this.bakes[this.currentBakeIndex]) {
          const existing = this.bakes[this.currentBakeIndex];
          if (existing.width === width && existing.height === height) {
            // DON'T clear the buffer - bake layers should accumulate across frames!
            
            // 🔥 CRITICAL: Unmark as burned so this layer can be composited again this frame
            existing.burned = false;
            
            // Switch drawing to this persistent bake layer (just like layer0)
            api.page(existing);
            
            // 🚨 CRITICAL FIX: page() updates $activePaintApi.screen but not $.screen (the Dollar Store API)
            // We need to manually update api.screen to point to the bake buffer so drawing actually goes there
            if (!api.screen) {
              api.screen = { width: existing.width, height: existing.height, pixels: existing.pixels };
            } else {
              api.screen.width = existing.width;
              api.screen.height = existing.height;
              api.screen.pixels = existing.pixels;
            }
            
            return this.currentBakeIndex;
          } else {
            // 🔄 RESIZE: Dimensions changed - preserve content by copying to new buffer
            const oldLayer = this.bakes[this.currentBakeIndex];
            const oldPixels = oldLayer.pixels;
            const oldWidth = oldLayer.width;
            const oldHeight = oldLayer.height;

            const resizedLayer = this.createOrReuseBuffer(width, height);
            resizedLayer.burned = false;

            if (oldPixels && oldPixels.length > 0 && !(oldPixels.buffer && oldPixels.buffer.detached)) {
              const copyWidth = Math.min(oldWidth, width);
              const copyHeight = Math.min(oldHeight, height);

              for (let y = 0; y < copyHeight; y++) {
                const srcOffset = y * oldWidth * 4;
                const destOffset = y * width * 4;
                const rowLength = copyWidth * 4;

                if (srcOffset + rowLength <= oldPixels.length && destOffset + rowLength <= resizedLayer.pixels.length) {
                  resizedLayer.pixels.set(oldPixels.subarray(srcOffset, srcOffset + rowLength), destOffset);
                }
              }
            }

            this.returnBufferToPool(oldLayer, oldWidth, oldHeight);
            this.bakes[this.currentBakeIndex] = resizedLayer;

            api.page(resizedLayer);

            if (!api.screen) {
              api.screen = { width: resizedLayer.width, height: resizedLayer.height, pixels: resizedLayer.pixels };
            } else {
              api.screen.width = resizedLayer.width;
              api.screen.height = resizedLayer.height;
              api.screen.pixels = resizedLayer.pixels;
            }

            return this.currentBakeIndex;
          }
        }
        
        // Create new painting buffer for this bake layer using pool
        const bakeBuffer = this.createOrReuseBuffer(width, height);
        bakeBuffer.burned = false;

        this.bakes[this.currentBakeIndex] = bakeBuffer;
        
        // Switch drawing to this persistent bake layer (just like layer0)
        api.page(bakeBuffer);
        
        // 🚨 CRITICAL FIX: page() updates $activePaintApi.screen but not $.screen (the Dollar Store API)
        // We need to manually update api.screen to point to the bake buffer so drawing actually goes there
        if (!api.screen) {
          api.screen = { width: bakeBuffer.width, height: bakeBuffer.height, pixels: bakeBuffer.pixels };
        } else {
          api.screen.width = bakeBuffer.width;
          api.screen.height = bakeBuffer.height;
          api.screen.pixels = bakeBuffer.pixels;
        }
        
        return this.currentBakeIndex;
      },

      // 🔥 Burn function - composites all visible layers into a single frozen buffer
      //        (burn zoom 1.5) - zooms all bake layers by 1.5x
      // This lets you apply transformations to the entire bake stack at once
      burn: (api, args = []) => {
        // 🧽 Clear erase target on layer transition
        if (api.setEraseTarget) api.setEraseTarget(null, 0);

        // 🎯 EMBEDDED CONTEXT: In embedded contexts, burn is a no-op since there's
        // no layer infrastructure. Just return early - the drawing is already on the buffer.
        if (this.isEmbeddedContext) {
          return 0;
        }
        
        // Get display screen dimensions (not api.screen which could be pointing to a buffer)
        // Use the saved displayBuffer dimensions to ensure consistency
        const width = this.displayBuffer?.width || api.screen?.width || 256;
        const height = this.displayBuffer?.height || api.screen?.height || 256;
        
        // 🔥 CRITICAL: Create burned buffer that will be updated in place
        // Reuse existing buffer when possible to minimize allocations
        if (this.burnedBuffer && this.burnedBuffer.width === width && this.burnedBuffer.height === height) {
          this.burnedBuffer.pixels.fill(0);
        } else {
          if (this.burnedBuffer) {
            this.returnBufferToPool(this.burnedBuffer, this.burnedBuffer.width, this.burnedBuffer.height);
          }
          this.burnedBuffer = this.createOrReuseBuffer(width, height);
        }
        
        // 🔥 CRITICAL: Switch to burned buffer for compositing
        // This sets the graph module buffer to point to our burnedBuffer
        api.page(this.burnedBuffer);
        
        // Composite layer0 first using optimized paste
        if (this.layer0 && this.layer0.pixels) {
          // Check dimensions match before pasting to avoid bounds errors
          if (this.layer0.width === width && this.layer0.height === height) {
            try {
              api.paste(this.layer0, 0, 0);
            } catch (error) {
              console.warn(`⚠️ Burn: Error pasting layer0:`, error.message);
            }
          } else {
            console.warn(`⚠️ Burn: Skipping layer0 paste due to dimension mismatch: layer0=${this.layer0.width}x${this.layer0.height}, burn=${width}x${height}`);
          }
        }
        
        // 🚀 OPTIMIZATION: Composite all non-burned bake layers on top
        // Cache length to avoid repeated .length lookups
        if (this.bakes) {
          const bakesLength = this.bakes.length;
          for (let i = 0; i < bakesLength; i++) {
            const bakeLayer = this.bakes[i];
            if (bakeLayer && bakeLayer.pixels && !bakeLayer.burned) {
              // Check dimensions match before pasting to avoid bounds errors
              if (bakeLayer.width === width && bakeLayer.height === height) {
                try {
                  api.paste(bakeLayer, 0, 0);
                } catch (error) {
                  console.warn(`⚠️ Burn: Error pasting bake layer ${i}:`, error.message);
                }
                // 🧽 Apply eraseMask: punch through all composited layers below
                if (bakeLayer.eraseMask) {
                  const dst = this.burnedBuffer.pixels;
                  const mask = bakeLayer.eraseMask;
                  const totalPixels = bakeLayer.width * bakeLayer.height;
                  for (let p = 0; p < totalPixels; p++) {
                    if (mask[p] > 0) {
                      const di = p * 4;
                      const normalAlpha = 1 - mask[p] / 255;
                      dst[di + 3] = (dst[di + 3] * normalAlpha + 0.5) | 0;
                      if (dst[di + 3] === 0) {
                        dst[di] = 32;
                        dst[di + 1] = 32;
                        dst[di + 2] = 32;
                      }
                    }
                  }
                }
              } else {
                console.warn(`⚠️ Burn: Skipping bake layer ${i} paste due to dimension mismatch: bake=${bakeLayer.width}x${bakeLayer.height}, burn=${width}x${height}`);
              }
            }
          }
          
        // 🚀 OPTIMIZATION: Mark all as burned in single pass (no redundant checks)
        for (let i = 0; i < bakesLength; i++) {
          const bakeLayer = this.bakes[i];
          if (bakeLayer) {
            bakeLayer.burned = true;
          }
        }
      }
      
      // Note: api.page() already set the graph module to use burnedBuffer
      // Subsequent operations (blur, sharpen, scroll) will operate on it
      // BUT we must leave the graph module pointing to burnedBuffer so those
      // operations modify the correct buffer!

      return 0; // Burned layer is always index 0
    },
      // � Tape function - loads and plays tape recordings as embedded video
      // Usage: (tape !CODE x y w h) - paste tape frame at position with dimensions
      //        (tape !CODE x y w h speed) - with playback speed (1.0 = normal)
      //        (tape !CODE x y) - paste at position with original dimensions
      //        (tape !CODE) - paste fullscreen
      tape: (api, args = []) => {
        if (args.length === 0) {
          console.warn("❗ tape function requires a tape code argument (e.g., !abc123)");
          return undefined;
        }

        // Parse tape code - remove ! prefix if present
        let tapeCode = unquoteString(args[0].toString());
        if (tapeCode.startsWith("!")) {
          tapeCode = tapeCode.slice(1);
        }

        // Validate tape code format (alphanumeric, typically 2 chars)
        if (!tapeCode || !/^[0-9A-Za-z]+$/.test(tapeCode)) {
          console.warn("❗ Invalid tape code:", tapeCode);
          return undefined;
        }

        // Parse position and dimensions
        const screenWidth = api.screen?.width || 256;
        const screenHeight = api.screen?.height || 256;
        let x = 0, y = 0, w = screenWidth, h = screenHeight, speed = 1.0;

        if (args.length >= 3) {
          x = this.evaluate(args[1], api, this.localEnv) || 0;
          y = this.evaluate(args[2], api, this.localEnv) || 0;
        }
        if (args.length >= 5) {
          w = this.evaluate(args[3], api, this.localEnv) || screenWidth;
          h = this.evaluate(args[4], api, this.localEnv) || screenHeight;
        }
        if (args.length >= 6) {
          speed = this.evaluate(args[5], api, this.localEnv) || 1.0;
        }

        // Check if tape is already loaded
        let tapeEmbed = this.tapeEmbeds.get(tapeCode);

        if (!tapeEmbed) {
          // Initialize tape embed and start loading
          tapeEmbed = {
            frames: [],
            frameIndex: 0,
            isLoading: true,
            timing: null,
            width: 0,
            height: 0,
            lastFrameTime: performance.now(),
            frameDuration: 1000 / 30, // Default 30fps
            loadError: null
          };
          this.tapeEmbeds.set(tapeCode, tapeEmbed);

          // Request tape load from bios via the api.send mechanism
          console.log(`📼 KidLisp: Loading tape !${tapeCode}...`);
          
          // Use the disk's send function if available
          if (api.send) {
            const zipUrl = `${typeof location !== 'undefined' ? location.origin : ''}/media/tapes/${tapeCode}`;
            api.send({
              type: "tape:preload",
              content: {
                tapeId: `kidlisp-${tapeCode}`,
                code: tapeCode,
                zipUrl: zipUrl,
                requestFrames: true // Request frames to be sent back
              }
            });
          } else {
            console.warn("❗ Cannot load tape - api.send not available");
            tapeEmbed.isLoading = false;
            tapeEmbed.loadError = "No send API";
          }

          return undefined; // Return undefined while loading
        }

        // If still loading, return undefined
        if (tapeEmbed.isLoading) {
          return undefined;
        }

        // If load error, show error and return
        if (tapeEmbed.loadError) {
          console.warn(`❗ Tape !${tapeCode} failed to load:`, tapeEmbed.loadError);
          return undefined;
        }

        // If no frames, return undefined
        if (!tapeEmbed.frames || tapeEmbed.frames.length === 0) {
          return undefined;
        }

        // Update frame based on time and speed
        const now = performance.now();
        const elapsed = now - tapeEmbed.lastFrameTime;
        const adjustedDuration = tapeEmbed.frameDuration / speed;
        
        if (elapsed >= adjustedDuration) {
          tapeEmbed.frameIndex = (tapeEmbed.frameIndex + 1) % tapeEmbed.frames.length;
          tapeEmbed.lastFrameTime = now;
        }

        // Get current frame
        const frame = tapeEmbed.frames[tapeEmbed.frameIndex];
        if (!frame) return undefined;

        // Draw the frame to the screen buffer
        // Frame is an ImageBitmap, paste supports it via ensureBufferPixels
        if (api.paste && frame) {
          try {
            // Use transform object to specify target dimensions
            const transform = { width: w, height: h };
            api.paste(frame, x, y, transform);
          } catch (e) {
            // If paste fails, log and continue
            console.warn(`📼 Tape frame paste error:`, e.message);
          }
        }

        return tapeEmbed.frameIndex;
      },

      // �🖼️ Embed function - loads cached KidLisp code and creates persistent animated layers
      // Usage: (embed $pie) - loads cached code in default 256x256 layer (fixed size for cache efficiency)
      //        (embed $pie 128 128) - loads cached code in 128x128 layer  
      //        (embed $pie 0 0 60 40) - loads cached code in 60x40 layer at position (0,0)
      //        (embed $pie 0 0 60 40 128) - loads cached code in 60x40 layer with alpha 128 (0-255, or 0.0-1.0)
      embed: (api, args = []) => {
        if (args.length === 0) {
          console.warn("❗ embed function requires a cached code argument");
          return undefined;
        }

        let cacheId = unquoteString(args[0].toString());

        // Strip $ prefix if present (allow both $OrqM and OrqM formats)
        if (cacheId.startsWith("$")) {
          cacheId = cacheId.slice(1);
        }

        // Simple validation - just check it's not empty and alphanumeric
        if (!cacheId || !/^[0-9A-Za-z]+$/.test(cacheId)) {
          console.warn("❗ Invalid cache code:", cacheId);
          return undefined;
        }

        // Source sharing is safe; recursive instance sharing is not. Reject
        // cycles on this ancestry path while allowing independent siblings.
        if (this.inclusionPath.includes(cacheId) || this.inclusionPath.length >= 32) {
          const reason = this.inclusionPath.includes(cacheId) ? "cycle" : "depth limit";
          const message = `KidLisp inclusion ${reason}: ${[...this.inclusionPath, cacheId].map(code => `$${code}`).join(" → ")}`;
          if (!this.inclusionErrors.has(message)) {
            this.inclusionErrors.add(message);
            console.warn(message);
          }
          return undefined;
        }

        // Parse dimensions, position, and alpha from arguments
        // Default to fullscreen at (0,0) with full opacity
        // Safety: Use 512x512 if screen not available yet (during parsing)
        const screenWidth = api.screen?.width || 512;
        const screenHeight = api.screen?.height || 512;
        let width = screenWidth, height = screenHeight, x = 0, y = 0, alpha = 255;
        let usesScreenDimensions = true; // Default to screen-responsive

        if (args.length >= 2) {
          if (args.length === 2) {
            // ($39i x) - x position only, y=0, fullscreen
            const evalX = this.evaluate(args[1], api, this.localEnv);
            x = (evalX !== undefined && evalX !== null) ? evalX : 0;
          } else if (args.length === 3) {
            // ($39i x y) - position only, fullscreen dimensions
            const evalX = this.evaluate(args[1], api, this.localEnv);
            const evalY = this.evaluate(args[2], api, this.localEnv);
            x = (evalX !== undefined && evalX !== null) ? evalX : 0;
            y = (evalY !== undefined && evalY !== null) ? evalY : 0;
          } else if (args.length === 4) {
            // (embed $pie x y size) - size becomes both width and height
            const evalX = this.evaluate(args[1], api, this.localEnv);
            const evalY = this.evaluate(args[2], api, this.localEnv);
            x = (evalX !== undefined && evalX !== null) ? evalX : 0;
            y = (evalY !== undefined && evalY !== null) ? evalY : 0;
            const sizeValue = this.evaluate(args[3], api, this.localEnv);
            
            // If size not provided, use screen width (square) and mark as screen-responsive
            if (!sizeValue) {
              usesScreenDimensions = true;
              width = screenWidth;
              height = screenWidth;
            } else {
              width = sizeValue;
              height = sizeValue;
            }
          } else if (args.length === 5) {
            // (embed $pie x y width height)
            const widthArg = args[3];
            const heightArg = args[4];

            // Check if using screen dimensions
            if ((typeof widthArg === 'string' && widthArg === 'w') ||
              (typeof heightArg === 'string' && heightArg === 'h')) {
              usesScreenDimensions = true;
            }

            const evalX = this.evaluate(args[1], api, this.localEnv);
            const evalY = this.evaluate(args[2], api, this.localEnv);
            x = (evalX !== undefined && evalX !== null) ? evalX : 0;
            y = (evalY !== undefined && evalY !== null) ? evalY : 0;
            
            const widthValue = this.evaluate(args[3], api, this.localEnv);
            const heightValue = this.evaluate(args[4], api, this.localEnv);
            
            // If width or height not provided, use screen dimensions and mark as screen-responsive
            if (!widthValue || !heightValue) {
              usesScreenDimensions = true;
            }
            
            width = widthValue || screenWidth;
            height = heightValue || screenHeight;
          } else if (args.length >= 6) {
            // (embed $pie x y width height alpha)
            const widthArg = args[3];
            const heightArg = args[4];

            // Check if using screen dimensions
            if ((typeof widthArg === 'string' && widthArg === 'w') ||
              (typeof heightArg === 'string' && heightArg === 'h')) {
              usesScreenDimensions = true;
            }

            const evalX = this.evaluate(args[1], api, this.localEnv);
            const evalY = this.evaluate(args[2], api, this.localEnv);
            x = (evalX !== undefined && evalX !== null) ? evalX : 0;
            y = (evalY !== undefined && evalY !== null) ? evalY : 0;
            const widthValue = this.evaluate(args[3], api, this.localEnv);
            const heightValue = this.evaluate(args[4], api, this.localEnv);
            
            // If width or height not provided, use screen dimensions and mark as screen-responsive
            if (!widthValue || !heightValue) {
              usesScreenDimensions = true;
            }
            
            width = widthValue || screenWidth;
            height = heightValue || screenHeight;
            alpha = this.evaluate(args[5], api, this.localEnv);
            // Support both 0-1 and 0-255 alpha ranges
            if (alpha !== undefined && alpha !== null && alpha <= 1 && alpha >= 0) {
              alpha = Math.floor(alpha * 255);
            }
            // Default to fully opaque if alpha parameter is undefined/null
            // But allow 0 to mean fully transparent
            if (alpha === undefined || alpha === null) {
              alpha = 255;
            }
          }
        }

        // Ensure dimensions are positive numbers and alpha is in valid range
        width = Math.max(1, Math.floor(width));
        height = Math.max(1, Math.floor(height));
        x = Math.floor(x);
        y = Math.floor(y);
        alpha = Math.max(0, Math.min(255, Math.floor(alpha)));

        // 🎯 EDGE SNAPPING: When an embed's edge is within 1px of the screen edge OR center,
        // extend it to close the gap. This fixes 1px gaps from integer division
        // (e.g., when w=513, w/2=256, and 256+256=512 leaves a 1px gap)
        const rightEdge = x + width;
        const bottomEdge = y + height;
        const halfWidth = Math.ceil(screenWidth / 2);
        const halfHeight = Math.ceil(screenHeight / 2);
        
        // Snap to screen edges
        if (rightEdge > 0 && rightEdge < screenWidth && screenWidth - rightEdge <= 1) {
          width = screenWidth - x;
        }
        if (bottomEdge > 0 && bottomEdge < screenHeight && screenHeight - bottomEdge <= 1) {
          height = screenHeight - y;
        }
        
        // Snap to center seam (for tiled layouts using w/2, h/2)
        // If a left-side embed's right edge is within 1px of center, extend to center
        if (x === 0 && rightEdge > 0 && rightEdge < halfWidth && halfWidth - rightEdge <= 1) {
          width = halfWidth;
        }
        // If a top-side embed's bottom edge is within 1px of center, extend to center
        if (y === 0 && bottomEdge > 0 && bottomEdge < halfHeight && halfHeight - bottomEdge <= 1) {
          height = halfHeight;
        }

        // 🚀 PERFORMANCE OPTIMIZATION: Normalize dimensions to reduce cache fragmentation during reframe
        // Use size buckets to allow cache reuse for similar dimensions
        // BUT: Skip normalization if using screen dimensions to ensure proper responsive behavior
        let normalizedWidth, normalizedHeight;
        if (usesScreenDimensions) {
          // For screen-responsive embeds, use actual dimensions and include screen size in cache key
          normalizedWidth = width;
          normalizedHeight = height;
        } else {
          normalizedWidth = width <= 128 ? 128 : width <= 256 ? 256 : width <= 512 ? 512 : width;
          normalizedHeight = height <= 128 ? 128 : height <= 256 ? 256 : height <= 512 ? 512 : height;
        }

        // Include screen dimensions in cache key for responsive embeds
        const screenSuffix = usesScreenDimensions ? `_screen${screenWidth}x${screenHeight}` : '';
        const layerKey = `${cacheId}_${normalizedWidth}x${normalizedHeight}_${x},${y}_${alpha}${screenSuffix}`;

        // 🔄 RESPONSIVE CACHE: Clear outdated screen-dependent entries before checking cache
        if (this.embeddedLayerCache && usesScreenDimensions) {
          const currentScreenKey = `_screen${screenWidth}x${screenHeight}`;
          const entriesToDelete = [];
          const layerIndicesToRemove = [];

          for (const [key, layer] of this.embeddedLayerCache.entries()) {
            // Look for cache keys that include screen dimensions but don't match current screen
            if (key.includes('_screen') && !key.includes(currentScreenKey)) {
              entriesToDelete.push(key);
              // Return buffer to pool before deletion
              if (layer && layer.buffer) {
                this.returnBufferToPool(layer.buffer, layer.width, layer.height);
              }
              // 🎯 FIX: Also track this layer for removal from embeddedLayers array
              if (this.embeddedLayers) {
                const layerIndex = this.embeddedLayers.findIndex(l => l.cacheId === key);
                if (layerIndex !== -1) {
                  layerIndicesToRemove.push(layerIndex);
                }
              }
            }
          }

          // Delete the outdated screen-dependent entries from cache
          if (entriesToDelete.length > 0) {
            entriesToDelete.forEach(key => {
              this.embeddedLayerCache.delete(key);
            });
            
            // 🎯 FIX: Remove corresponding layers from embeddedLayers array (in reverse order to preserve indices)
            if (layerIndicesToRemove.length > 0 && this.embeddedLayers) {
              layerIndicesToRemove.sort((a, b) => b - a); // Sort descending
              layerIndicesToRemove.forEach(idx => {
                this.embeddedLayers.splice(idx, 1);
              });
              console.log(`✨ Cleared ${entriesToDelete.length} outdated responsive cache entries and ${layerIndicesToRemove.length} embedded layers`);
            }
          }
        }

        // Check if this embedded layer already exists - RETURN IMMEDIATELY if found
        if (this.embeddedLayerCache && this.embeddedLayerCache.has(layerKey)) {
          const existingLayer = this.embeddedLayerCache.get(layerKey);

          // 🛑 CRITICAL: Check if layer has been disabled due to failures
          if (existingLayer.disabled) {
            // console.log(`🛑 Skipping disabled embedded layer ${layerKey} (${existingLayer.failureCount || 0} failures)`);
            return undefined;
          }

          // Always update position and alpha for this specific call
          existingLayer.x = x;
          existingLayer.y = y;
          existingLayer.alpha = alpha;

          // If dimensions don't match exactly, we need to handle the scaling
          if (existingLayer.width !== width || existingLayer.height !== height) {
            // For performance, we'll render at the cached size but paste at the requested position
            // This avoids recreating buffers during reframe operations
          }
          // console.log("♻️ Using existing embedded layer:", layerKey);

          // Check if we're in a timing context (like 3s...) and if this embed should be active
          if (this.currentTimingContext) {
            const timingCtx = this.currentTimingContext;

            // Check if this embed call matches the currently selected argument
            const selectedArg = timingCtx.selectedArg;
            let isCurrentlySelected = false;

            if (Array.isArray(selectedArg) && selectedArg.length > 0) {
              // Check if the selected argument starts with this cache ID
              isCurrentlySelected = selectedArg[0] === `$${cacheId}`;
            } else if (typeof selectedArg === "string") {
              // Check if the selected argument is this cache ID directly
              isCurrentlySelected = selectedArg === `$${cacheId}`;
            }

            // If this embed is not the currently selected argument, skip ALL rendering and pasting
            if (!isCurrentlySelected) {
              console.log(`⏸️ SKIPPING EMBED ${cacheId} - not selected. Current:`, JSON.stringify(selectedArg));
              return undefined; // Return undefined to prevent any pasting or rendering
            } else {
              console.log(`✅ ALLOWING EMBED ${cacheId} - is selected`);
            }
          }

          // Always re-evaluate layers every frame.
          // The shouldLayerEvaluate optimization was freezing layers in bundles/keeps,
          // causing all-black output when pieces use dynamic content not in the keyword list.
          const shouldExecute = true;

          // Always render nested embedded layers when called from within another embedded layer
          // This ensures nested embeds like ($pie ...) and ($febs ...) actually execute
          const shouldRender = this.updateEmbeddedLayer(api, existingLayer);
          // Nested instances evaluate directly rather than entering the root
          // module's final composite phase. Their children must paint here.
          if (this.isNestedInstance) this.compositeEmbeddedLayer(api, existingLayer);

          // In preserve mode (stateless rendering), we still need to paste immediately because
          // the layer positions might be different on each call. However, renderEmbeddedLayers()
          // will also render them at the end, so we need to ensure proper compositing.
          if (existingLayer.buffer && api.paste) {
            // console.log(`🔄 embed() calling pasteWithAlpha: buffer=${existingLayer.buffer.width}x${existingLayer.buffer.height}, pos=(${x},${y}), alpha=${existingLayer.alpha}`);
            // Always use alpha blending to properly handle pixels with alpha channels
            // 🚨 FIX: Don't paste here! Let the composite phase handle it to avoid double-pasting and layer0 contamination.
            // this.pasteWithAlpha(api, existingLayer.buffer, x, y, existingLayer.alpha);
          } else {
            // console.log(`🚫 embed() NOT calling pasteWithAlpha: hasBuffer=${!!existingLayer.buffer}, hasPaste=${!!api.paste}`);
          }

          return existingLayer;
        }

        // Initialize cache if needed
        if (!this.embeddedLayerCache) {
          this.embeddedLayerCache = new Map();
        }

        // Embedded layer creation debug log removed for performance

        // Mark this $code as loading for syntax highlighting
        this.loadingEmbeddedLayers.add(cacheId);

        // Check if we already have the source code cached
        if (this.embeddedSourceCache.has(cacheId)) {
          const cachedSource = this.embeddedSourceCache.get(cacheId);
          // Mark as loaded since we have cached source
          this.loadingEmbeddedLayers.delete(cacheId);
          this.loadedEmbeddedLayers.add(cacheId);
          return this.createEmbeddedLayerFromSource(cachedSource, cacheId, layerKey, width, height, x, y, alpha, api);
        }

        // 🎯 OBJKT CACHE CHECK: Try to get source from global OBJKT cache synchronously
        const globalScope = (function() {
          if (typeof window !== 'undefined') return window;
          if (typeof globalThis !== 'undefined') return globalThis;
          if (typeof global !== 'undefined') return global;
          if (typeof self !== 'undefined') return self;
          return {};
        })();

        if (globalScope.objktKidlispCodes && globalScope.objktKidlispCodes[cacheId]) {
          const teiaSource = globalScope.objktKidlispCodes[cacheId];
          console.log(`🎯 Using OBJKT cached code for embedded layer: ${cacheId}`);
          // Cache it in embeddedSourceCache for future use
          this.embeddedSourceCache.set(cacheId, teiaSource);
          // Mark as loaded since we have the source
          this.loadingEmbeddedLayers.delete(cacheId);
          this.loadedEmbeddedLayers.add(cacheId);
          return this.createEmbeddedLayerFromSource(teiaSource, cacheId, layerKey, width, height, x, y, alpha, api);
        }

        // Check if we're already fetching this source to prevent duplicates
        const fetchKey = `${cacheId}_fetching_source`;
        if (this.embeddedLayerCache.has(fetchKey)) {
          return this.embeddedLayerCache.get(fetchKey);
        }

        // 🚀 NON-BLOCKING APPROACH: Create placeholder layer immediately, fetch source in background

        // Create a placeholder layer with loading indicator for immediate rendering
        const placeholderSource = `(fps 24)
(wipe 32 32 32 128)
(ink 200 200 200)
(write (+ "Loading " ${JSON.stringify(cacheId)} "...") 4 4)`;

        const placeholderLayer = this.createEmbeddedLayerFromSource(
          placeholderSource,
          cacheId,
          layerKey,
          width,
          height,
          x,
          y,
          alpha,
          api
        );

        console.log(`✅ Placeholder layer created for ${cacheId}:`, placeholderLayer ? 'success' : 'failed');

        // Start background fetch without blocking the render
        const backgroundFetch = Promise.race([
          getCachedCodeMultiLevel(cacheId),
          new Promise((resolve) => {
            setTimeout(() => {
              resolve(null);
            }, 10000);
          })
        ]).then(source => {
          // Remove fetch marker
          this.embeddedLayerCache.delete(fetchKey);

          // Mark as no longer loading and now loaded
          this.loadingEmbeddedLayers.delete(cacheId);
          this.loadedEmbeddedLayers.add(cacheId);

          if (!source) {
            source = `(fps 24)
(wipe red)
(ink yellow)
(line 0 64 128 64)
(ink green)  
(line 64 0 64 128)`;
          }

          // Cache the source code for future use
          this.embeddedSourceCache.set(cacheId, source);

          // Update the existing layer with real source code
          if (placeholderLayer && this.embeddedLayerCache.has(layerKey)) {
            const existingLayer = this.embeddedLayerCache.get(layerKey);
            if (existingLayer) {
              // Clear the placeholder buffer
              if (existingLayer.buffer && existingLayer.buffer.pixels) {
                existingLayer.buffer.pixels.fill(0);
              }

              // Update with real source and reparse
              existingLayer.source = source;
              existingLayer.sourceCode = source;
              existingLayer.kidlispInstance.source = source; // Store in instance for dynamic content detection
              existingLayer.parsedCode = existingLayer.kidlispInstance.parse(source);
              // Real source loaded — re-detect firstLineColor and re-bake on next render.
              existingLayer.kidlispInstance.firstLineColor = null;
              existingLayer.kidlispInstance.ast = JSON.parse(
                JSON.stringify(existingLayer.parsedCode),
              );
              existingLayer.kidlispInstance.detectFirstLineColor();
              existingLayer.firstLineColorApplied = false;

              // Reset timing for fresh start
              existingLayer.localFrameCount = 0;
              existingLayer.timingPattern = this.extractTimingPattern(source);

              console.log(`🔄 Updated embedded layer ${cacheId} with real source code`);
            }
          }

          return placeholderLayer;
        }).catch(error => {
          console.error("❌ Error fetching embedded layer source:", cacheId, error);
          // Remove fetch marker on error
          this.embeddedLayerCache.delete(fetchKey);
          return placeholderLayer; // Return placeholder even on error
        });

        // Store the background fetch promise but don't wait for it
        this.embeddedLayerCache.set(fetchKey, backgroundFetch);

        // Return the placeholder layer immediately for non-blocking render
        return placeholderLayer;
      },

      jump: (api, args = [], env) => {
        if (args.length === 0) {
          console.warn("❗ jump function requires a destination argument");
          return;
        }

        // Special handling for $code arguments - don't evaluate them, use as strings
        let destination = args[0];

        // If it's a $code token (string starting with $), use it directly
        if (typeof destination === "string" && destination.startsWith("$")) {
          // Keep the $code as-is for the jump
          destination = destination;
        } else if (typeof destination === "string") {
          // Regular string argument, remove quotes if present
          destination = unquoteString(destination);
        } else {
          // For other types, evaluate them first
          destination = this.evaluate(destination, api, env);

          // Handle the result of evaluation
          if (typeof destination === "object" && destination !== null) {
            // If it's an object (like from $code evaluation), convert to string
            if (destination.toString && typeof destination.toString === "function") {
              destination = destination.toString();
            } else {
              console.warn("❗ Invalid jump destination type:", typeof destination);
              return;
            }
          } else {
            // Convert other types to string
            destination = String(destination);
          }
        }

        // 🚀 Optimization: Check cache for $code destinations
        if (typeof destination === "string" && destination.startsWith("$")) {
          const cacheId = destination.slice(1); // Remove $ prefix

          // Check if we have the code cached locally
          if (globalCodeCache.has(cacheId)) {
            console.log(`🚀 KidLisp fast-jumping to cached code: ${destination} (no network request needed)`);
          } else {
            console.log(`🚀 KidLisp jumping to ${destination} (will check IndexedDB and network if needed)`);
          }
        }

        // Optional parameters for jump function
        const ahistorical = args.length > 1 ? args[1] : false;
        const alias = args.length > 2 ? args[2] : false;

        // Call the underlying jump API function
        if (api.jump) {
          console.log("🚀 KidLisp jumping to:", destination);
          api.jump(destination, ahistorical, alias);
        } else {
          console.warn("❗ Jump API function not available");
        }
      },
    };

    return this.globalEnvCache;
  }

  // Context-aware randomization for ? tokens
  contextAwareRandom(functionName, argIndex, api) {
    const width = api.screen?.width || 256;
    const height = api.screen?.height || 256;

    // Define context-aware ranges for different functions and argument positions
    const contextRanges = {
      box: [
        { min: 0, max: width },   // x position (arg 0)
        { min: 0, max: height },  // y position (arg 1)
        { min: 10, max: 100 },    // width (arg 2)
        { min: 10, max: 100 },    // height (arg 3)
      ],
      line: [
        { min: 0, max: width },   // x1 (arg 0)
        { min: 0, max: height },  // y1 (arg 1)
        { min: 0, max: width },   // x2 (arg 2)
        { min: 0, max: height },  // y2 (arg 3)
      ],
      circle: [
        { min: 0, max: width },   // x position (arg 0)
        { min: 0, max: height },  // y position (arg 1)
        { min: 5, max: 50 },      // radius (arg 2)
      ],
      tri: [
        { min: 0, max: width },   // x1 position (arg 0)
        { min: 0, max: height },  // y1 position (arg 1)
        { min: 0, max: width },   // x2 position (arg 2)
        { min: 0, max: height },  // y2 position (arg 3)
        { min: 0, max: width },   // x3 position (arg 4)
        { min: 0, max: height },  // y3 position (arg 5)
      ],
      write: [
        { min: 0, max: width },   // x position (arg 1, since arg 0 is text)
        { min: 0, max: height },  // y position (arg 2)
      ],
      ink: [
        { min: 0, max: 255 },     // red (arg 0)
        { min: 0, max: 255 },     // green (arg 1)
        { min: 0, max: 255 },     // blue (arg 2)
        { min: 0, max: 255 },     // alpha (arg 3)
      ],
      flood: [
        { min: 0, max: width },   // x position (arg 0)
        { min: 0, max: height },  // y position (arg 1)
      ],
      embed: [
        // arg 0 is the cache code (string), so no range for that
        { min: 32, max: 512 },    // width (arg 1)
        { min: 32, max: 512 },    // height (arg 2)
        { min: 0, max: width },   // x position (arg 3 in 5-arg version)
        { min: 0, max: height },  // y position (arg 4 in 5-arg version)
        { min: 32, max: 512 },    // width (arg 5 in 5-arg version)
        { min: 32, max: 512 },    // height (arg 6 in 5-arg version)
      ],
    };

    // Get the range for this function and argument index
    const functionRanges = contextRanges[functionName];
    if (functionRanges && functionRanges[argIndex]) {
      const range = functionRanges[argIndex];
      return Math.floor(this.seededRandom() * (range.max - range.min + 1)) + range.min;
    }

    // Default range if no specific context is defined
    return Math.floor(this.seededRandom() * 256);
  }

  // Fast evaluation for common expressions to avoid full recursive evaluation
  fastEval(expr, api, env) {
    if (!this.execution) return this._fastEval(expr, api, env);
    this.execution.enter(expr);
    try { return this._fastEval(expr, this.execution.bindApi(api), env); }
    finally { this.execution.exit(); }
  }

  _fastEval(expr, api, env) {
    if (typeof expr === "number") return expr;
    if (typeof expr === "string") {
      // Handle randomization token
      if (expr === "?") {
        // Generate a random number from 0 to 255 (default range)
        return Math.floor(this.seededRandom() * 256);
      }

      // Handle negative identifiers like "-frame", "-width", etc.
      if (expr.startsWith("-") && expr.length > 1) {
        const baseIdentifier = expr.substring(1);
        const baseValue = this.fastEval(baseIdentifier, api, env);
        if (typeof baseValue === "number") {
          return -baseValue;
        }
      }

      // Fast variable lookup - don't cache iterator variables that change frequently
      let value;
      if (Object.prototype.hasOwnProperty.call(this.localEnv, expr)) {
        value = this.localEnv[expr];
      } else if (env && Object.prototype.hasOwnProperty.call(env, expr)) {
        value = env[expr];
      } else if (Object.prototype.hasOwnProperty.call(this.globalDef, expr)) {
        value = this.globalDef[expr];
        
        // 🎤 Special case: Trigger mic connection on first access
        if (expr === "mic") {
          console.log("🎤 Mic global accessed! Current value:", this.globalDef.mic.toFixed(3));
          this.requestMicrophoneConnection(api);
        }
        // 🔊 Debug: log amp access periodically
        if (expr === "amp" && this.frameCount % 60 === 0) {
          console.log("🔊 KL amp resolved:", value, "globalDef.amp:", this.globalDef.amp);
        }
      }

      if (value !== undefined) {
        return value;
      }

      // Check global environment
      const globalEnv = this.getGlobalEnv();
      value = globalEnv[expr];
      if (typeof value === "function") {
        // Don't call functions for fade strings - return them as-is so they can be passed to ink()
        if (expr.startsWith("fade:")) {
          return expr; // Return the fade string directly
        }
        value = value(api, []); // Pass empty args array for functions called as variables
        return value; // Return the function result directly, even if it's undefined
      }

      // 🎯 Handle dollar code strings like $bop
      if (expr.startsWith("$") && expr.length > 1) {
        const cacheId = expr.slice(1);
        if (/^[a-zA-Z0-9]{1,12}$/.test(cacheId)) {
          console.log(`🎯 Processing dollar code: ${expr} -> cacheId: ${cacheId}`);
          const embedFunc = globalEnv.embed;
          if (embedFunc) {
            console.log(`🔧 Calling embed function for ${expr}`);
            return embedFunc(api, [cacheId]);
          } else {
            console.warn("❌ embed function not found in global environment");
            return expr;
          }
        }
      }

      // A NOTE IS A LITERAL. `c4`, `f#3`, `bb5` evaluate to themselves, the way a
      // number does — so you can write (bell e5) instead of (bell "e5"), and the
      // language stays sayable out loud. Only when nothing else has claimed the
      // name, so a variable called `e5` still wins if you defined one.
      if (value === undefined && NOTE_LITERAL.test(expr)) return expr;

      // If we get here and expr looks like an identifier but wasn't found,
      // flag it as an unknown word (same as function head detection)
      if (value === undefined && validIdentifierRegex.test(expr) &&
          !this.unknownWordsLogged?.has(expr) &&
          expr !== "fps" && expr !== "s" && expr.length > 1) {
        this.unknownWordsLogged?.add(expr);
        // Include embedded source ID if this is from an embedded piece
        const sourcePrefix = this.embeddedSourceId ? `[$${this.embeddedSourceId}] ` : '';
        const msg = `❌ ${sourcePrefix}Unknown KidLisp word: ${expr}`;
        
        // Try to find location in source
        let loc = null;
        if (this.currentSource && typeof this.currentSource === "string") {
          const regex = new RegExp(`\\b${expr}\\b`);
          const match = this.currentSource.match(regex);
          if (match) {
            const offset = this.currentSource.indexOf(match[0]);
            if (offset >= 0) {
              loc = kidlispOffsetToLineCol(this.currentSource, offset);
            }
          }
        }
        
        if (isKidlispConsoleEnabled()) {
          postKidlispConsole("error", msg, { kind: "unknown-word", loc, embeddedSource: this.embeddedSourceId });
        }
        console.error(msg);
      }

      const result = value !== undefined ? value : expr;
      return result;
    }

    // Fast math expression evaluation - Enhanced for nested operations
    if (Array.isArray(expr) && expr.length === 3) {
      const [op, left, right] = expr;
      if (op === "+" || op === "-" || op === "*" || op === "/" || op === "%") {
        const leftVal = this.fastEval(left, api, env);
        const rightVal = this.fastEval(right, api, env);

        // Only proceed if both are numbers
        if (typeof leftVal === "number" && typeof rightVal === "number") {
          switch (op) {
            case "+":
              return leftVal + rightVal;
            case "-":
              return leftVal - rightVal;
            case "*":
              return leftVal * rightVal;
            case "/":
              return rightVal !== 0 ? leftVal / rightVal : 0; // Prevent division by zero
            case "%":
              return rightVal !== 0 ? leftVal % rightVal : 0;
          }
        }
      }
    }

    // 🚀 ULTRA-PERFORMANCE: Optimize complex positioning expressions like (mod (+ (* i 67) (* frame 0.5)) width)
    if (Array.isArray(expr) && expr.length === 3 && expr[0] === "mod") {
      const [, innerExpr, modulus] = expr;

      // Handle (mod (+ (* i N) (* frame M)) dimension) pattern
      if (Array.isArray(innerExpr) && innerExpr.length === 3 && innerExpr[0] === "+") {
        const [, leftTerm, rightTerm] = innerExpr;

        // Check if both terms are multiplication expressions
        if (Array.isArray(leftTerm) && leftTerm.length === 3 && leftTerm[0] === "*" &&
          Array.isArray(rightTerm) && rightTerm.length === 3 && rightTerm[0] === "*") {

          // Fast evaluation of both multiplication terms
          const leftResult = this.fastEval(leftTerm[1], api, env) * this.fastEval(leftTerm[2], api, env);
          const rightResult = this.fastEval(rightTerm[1], api, env) * this.fastEval(rightTerm[2], api, env);
          const sum = leftResult + rightResult;
          const modValue = this.fastEval(modulus, api, env);

          if (typeof sum === "number" && typeof modValue === "number" && modValue !== 0) {
            return sum % modValue;
          }
        }
      }

      // Fallback: evaluate inner expression and apply modulo
      const innerValue = this.fastEval(innerExpr, api, env);
      const modValue = this.fastEval(modulus, api, env);

      if (typeof innerValue === "number" && typeof modValue === "number" && modValue !== 0) {
        return innerValue % modValue;
      }
    }

    // 🚀 OPTIMIZATION: Handle common shape coordinate patterns
    // Patterns like (- (/ width 2) 8), (+ (/ width 2) 8), etc.
    if (Array.isArray(expr) && expr.length === 3) {
      const [op, left, right] = expr;

      // Pattern: (- (/ width 2) offset) or (+ (/ width 2) offset)
      if ((op === "+" || op === "-") && Array.isArray(left) && left.length === 3) {
        const [innerOp, innerLeft, innerRight] = left;

        // Check for (/ width 2) or (/ height 2) pattern
        if (innerOp === "/" && typeof innerLeft === "string" &&
          (innerLeft === "width" || innerLeft === "height") &&
          typeof innerRight === "number" && innerRight === 2) {

          const dimension = this.fastEval(innerLeft, api, env);
          const offset = this.fastEval(right, api, env);

          if (typeof dimension === "number" && typeof offset === "number") {
            const halfDimension = dimension / 2;
            return op === "+" ? halfDimension + offset : halfDimension - offset;
          }
        }
      }
    }

    // Fall back to full evaluation
    return this.evaluate(expr, api, env);
  }

  // Optimized function resolution
  resolveFunction(head, api, env) {
    // � ULTRA-PERFORMANCE: Pre-cache common functions to avoid repeated lookups
    if (!this.globalFunctionCache) {
      this.globalFunctionCache = new Map();

      // Pre-populate cache with most common functions to avoid expensive lookups
      const globalEnv = this.getGlobalEnv();
      const commonFunctions = ['ink', 'box', 'line', 'circle', 'write', 'repeat', 'choose', 'blur', 'shape', 'tri', 'wipe'];

      for (const funcName of commonFunctions) {
        if (globalEnv[funcName]) {
          this.globalFunctionCache.set(funcName, { type: "global", value: globalEnv[funcName] });
        }
      }

      // console.log(`🚀 Pre-cached ${this.globalFunctionCache.size} common functions for performance`);
    }

    // 🚀 FAST PATH: Check global function cache first for common functions
    if (this.globalFunctionCache.has(head)) {
      return this.globalFunctionCache.get(head);
    }

    // �🔍 DEBUG: Log function resolution for performance tracking (only for uncached functions now)
    // if (['repeat', 'blur', 'shape', 'write', 'choose', 'ink'].includes(head)) {
    // console.log(`🔍 RESOLVE: Function '${head}' being resolved (cache miss)`);
    // }

    // Check local cache
    const cacheKey = `${head}_${this.localEnvLevel}`;
    if (this.functionCache.has(cacheKey)) {
      return this.functionCache.get(cacheKey);
    }

    let result = null;

    // Special handling for $-prefixed cache codes - treat them as callable functions
    if (typeof head === "string" && head.startsWith("$") && head.length > 1) {
      const cacheId = head.slice(1);
      if (/^[0-9A-Za-z]{3,12}$/.test(cacheId)) {
        // Create a dynamic function that calls embed with the cache code
        const cacheFunction = (api, args = []) => {
          // Debug: Log when cache functions are called
          // Call the embed command with the cache ID and arguments
          const globalEnv = this.getGlobalEnv();
          const embedFunc = globalEnv.embed;
          if (embedFunc) {
            // Create arguments array: [cacheId, ...dimensions]
            const embedArgs = [cacheId, ...args];
            // Embed debug log removed for performance
            return embedFunc(api, embedArgs);
          } else {
            console.warn("❌ embed function not found in global environment");
            return undefined;
          }
        };
        result = {
          type: "cache",
          value: cacheFunction
        };
      }
    }

    // If not a cache code, proceed with normal resolution
    if (!result) {
      // Fast lookup order: local -> env -> global -> globalDef -> api
      // SPECIAL CASE: Force blur to always use global environment for consistent behavior
      if (head === 'blur' && existing(this.getGlobalEnv()[head])) {
        result = { type: "global", value: this.getGlobalEnv()[head] };
      }
      // SPECIAL CASE: In embedded layers, prioritize embedded API for certain functions
      else if (this.isNestedInstance && api && typeof api[head] === "function" &&
        (head === 'scroll' || head === 'flip' || head === 'spin' || head === 'zoom' || head === 'suck' ||
          head === 'contrast' || head === 'shear' || head === 'brightness' || head === 'line')) {
        result = { type: "api", value: api[head] };
      } else if (existing(this.localEnv[head])) {
        result = { type: "local", value: this.localEnv[head] };
      } else if (existing(env?.[head])) {
        result = { type: "env", value: env[head] };
      } else if (existing(this.getGlobalEnv()[head])) {
        result = { type: "global", value: this.getGlobalEnv()[head] };
      } else if (existing(this.globalDef[head])) {
        result = { type: "globalDef", value: this.globalDef[head] };
      } else if (existing(api[head]) && typeof api[head] === "function") {
        result = { type: "api", value: api[head] };
      }
    }

    // Cache the result (but not for local env since it changes, and not for cache codes since they're dynamic)
    if (result && result.type !== "local" && result.type !== "cache") {
      this.functionCache.set(cacheKey, result);
    }

    return result;
  }

  evaluate(parsed, api = {}, env, inArgs, isTopLevel = false, expressionIndex = 0) {
    if (!this.execution) return this._evaluate(parsed, api, env, inArgs, isTopLevel, expressionIndex);
    this.execution.enter(parsed);
    const depth = this.evalDepth;
    const level = this.localEnvLevel;
    const local = this.localEnv;
    try {
      const result = this._evaluate(parsed, this.execution.bindApi(api), env, inArgs, isTopLevel, expressionIndex);
      if (this.execution.state.error) throw this.execution.state.error;
      return result;
    } finally {
      // Budget exceptions must unwind function scope and depth, including early returns.
      this.evalDepth = depth;
      this.localEnvLevel = level;
      this.localEnv = local;
      this.execution.exit();
    }
  }

  _evaluate(parsed, api = {}, env, inArgs, isTopLevel = false, expressionIndex = 0) {
    // 🎨 DEFAULT PATTERN: If no code provided, show a checkerboard pattern
    // Note: 0 is a valid value, so we must check for undefined/null/empty string explicitly
    if (parsed === undefined || parsed === null || parsed === "" || (Array.isArray(parsed) && parsed.length === 0)) {
      if (api.wipe && api.ink && api.box) {
        // Draw a simple checkerboard pattern
        api.wipe(240, 240, 240); // Light gray background
        api.ink(60, 60, 60); // Dark gray squares
        const size = 32; // Size of each square
        const cols = Math.ceil((api.screen?.width || 256) / size);
        const rows = Math.ceil((api.screen?.height || 256) / size);
        for (let y = 0; y < rows; y++) {
          for (let x = 0; x < cols; x++) {
            if ((x + y) % 2 === 0) {
              api.box(x * size, y * size, size, size);
            }
          }
        }
      }
      return undefined;
    }
    
    // 🌀 CHAOS MODE: Generate artistic visuals from invalid/random input
    if (Array.isArray(parsed) && parsed.length === 1 && 
        Array.isArray(parsed[0]) && parsed[0][0] === '__chaos__') {
      return this.evaluateChaos(parsed[0][1], api);
    }
    
    // 📊 Execution trace for kidlisp.com visualization
    const tracing = isKidlispTraceEnabled();
    if (tracing) {
      traceEnter(parsed);
    }
    
    // 🐛 Track current expression for debugging
    const prevExpression = this.currentEvaluatingExpression;
    if (!this.inkStateSet && kidlispInkLoggingEnabled()) {
      this.currentEvaluatingExpression = Array.isArray(parsed) ? 
        `(${parsed[0]} ...)` : 
        String(parsed).substring(0, 30);
    }
    
    const evalStart = this.startTiming('evaluate');
    perfStart("evaluate-total");
    if (VERBOSE) console.log("➗ Evaluating:", parsed);

    // 🔍 DEBUG: Track expensive evaluations - disabled for performance
    const shouldLog = false;  // Completely disable evaluation logging for performance

    // 🔍 PERFORMANCE DEBUG: Log slow operations  
    let perfTimer;
    if (shouldLog) {
      const exprName = Array.isArray(parsed) ?
        `${parsed[0]}${parsed.length > 1 ? '(...)' : ''}` :
        String(parsed).substring(0, 20);
      // console.log(`🔍 EVAL START: ${exprName}`);
      perfTimer = performance.now();
    }

    if (shouldLog) {
      // console.log(`🐌 EVAL START: ${Array.isArray(parsed) ? parsed[0] : 'primitive'} (depth: ${this.evalDepth || 0})`);
    }

    // �🚨 RECURSION LIMITER: Prevent runaway evaluation loops
    if (!this.evalDepth) this.evalDepth = 0;
    this.evalDepth++;

    // 🚀 PERFORMANCE: Simple frame-level caching for expensive expressions
    const needsCaching = Array.isArray(parsed) && parsed.length > 0;
    let cacheKey = null;
    if (needsCaching && this.perf.enabled && !this.execution) {
      // Create a simple cache key from the expression structure
      const head = parsed[0];
      // Only cache mathematical operations that are pure and don't contain time-varying variables
      if (typeof head === 'string' &&
        (head === 'sin' || head === 'cos' || head === 'mod' || head === '+' || head === '-' ||
          head === '*' || head === '/' || head === 'min' || head === 'max' || head === 'abs')) {

        // Check if expression contains time-varying variables that shouldn't be cached
        const exprString = JSON.stringify(parsed);
        const hasTimeVars = exprString.includes('frame') || exprString.includes('amplitude') ||
          exprString.includes('clock') || exprString.includes('speaker') ||
          exprString.includes('"i"') || exprString.includes('"j"') ||
          exprString.includes('"n"') || exprString.includes('"x"') ||
          exprString.includes('"y"') || exprString.includes('random');

        // Only cache if it doesn't contain time-varying variables
        if (!hasTimeVars) {
          cacheKey = exprString + '_' + this.frameCount;
          if (!this.frameCache) this.frameCache = new Map();
          if (this.frameCache.has(cacheKey)) {
            const cachedResult = this.frameCache.get(cacheKey);
            if (tracing) traceExit(parsed, cachedResult);
            this.evalDepth--;
            this.endTiming('evaluate', evalStart);
            perfEnd("evaluate-total");
            return cachedResult;
          }
        }
      }
    }

    // Set KidLisp context for dynamic fade evaluation
    if (api.setKidLispContext) {
      api.setKidLispContext(this, api, env);
    }

    let body;

    // Get global environment for this instance
    perfStart("get-global-env");
    const globalEnv = this.getGlobalEnv();
    perfEnd("get-global-env");

    // Add screen reference directly to global environment
    if (api.screen) {
      globalEnv.screen = api.screen;
    }

    // Create local environment for a function that temporarily keeps the params.
    if (parsed.body) {
      const newLocalEnv = {};

      body = parsed.body;

      parsed.params.forEach((param, i) => {
        // inArgs are already evaluated arguments, so just bind them directly
        if (i < inArgs.length) {
          newLocalEnv[param] = inArgs[i];
        } else {
          console.warn(
            `Parameter ${param} at index ${i} has no corresponding argument`,
          );
          newLocalEnv[param] = undefined;
        }
      });

      // Set up the new local environment
      this.localEnvLevel += 1;
      if (!this.localEnvStore[this.localEnvLevel]) {
        this.localEnvStore[this.localEnvLevel] = {};
      }
      // Copy existing environment and add new bindings
      this.localEnvStore[this.localEnvLevel] = {
        ...this.localEnv,
        ...newLocalEnv,
      };
      this.localEnv = this.localEnvStore[this.localEnvLevel];

      if (VERBOSE)
        console.log("Running:", body, "with environment:", this.localEnv);
    } else {
      // Or just evaluate with the global environment, ensuring it's an array.
      // If parsed is an array that looks like a function call, wrap it
      if (
        Array.isArray(parsed) &&
        parsed.length > 0 &&
        typeof parsed[0] === "string"
      ) {
        body = [parsed]; // Wrap the function call
      } else {
        body = Array.isArray(parsed) ? parsed : [parsed];
      }
    }

    if (VERBOSE) console.log("🏃 Body:", body);
    // console.log("🎯 BODY DEBUG - length:", body.length, "items:", JSON.stringify(body));

    // 🎨 First-line color shorthand: If the first item is just a color name,
    // consume it so it doesn't get evaluated as a function call.
    // The actual wipe is handled by the paint setup via this.firstLineColor.
    if (body.length > 0 && !parsed.body) {
      const firstItem = body[0];
      let colorName = null;

      // Check if the first three or four items are RGB/RGBA values (e.g., 255 0 0 or 255 0 0 128)
      if (body.length >= 3 && 
          typeof body[0] === "number" && 
          typeof body[1] === "number" && 
          typeof body[2] === "number") {
        const r = body[0];
        const g = body[1];
        const b = body[2];
        
        // Check if there's a fourth value for alpha
        const hasAlpha = body.length >= 4 && typeof body[3] === "number";
        const a = hasAlpha ? body[3] : 255;
        
        // Validate RGB(A) range (0-255)
        if (r >= 0 && r <= 255 && g >= 0 && g <= 255 && b >= 0 && b <= 255 && a >= 0 && a <= 255) {
          // First-line color is handled by the paint setup ($.wipe(this.firstLineColor))
          // Just consume the tokens so they don't get evaluated as function calls
          body = body.slice(hasAlpha ? 4 : 3);

          // Skip the rest of the color detection since we handled RGB/RGBA
          if (body.length === 0) {
            return undefined; // Nothing left to evaluate
          }
        }
      }

      // Check if it's a bare string color name (first-line shorthand)
      if (typeof firstItem === "string") {
        colorName = firstItem;
      }
      // Also check for single-element arrays like ["blue"] from (blue)
      else if (Array.isArray(firstItem) && firstItem.length === 1 && typeof firstItem[0] === "string") {
        colorName = firstItem[0];
      }

      if (colorName) {
        const globalEnv = this.getGlobalEnv();
        let isValidFirstLineColor = false;

        // Check if it's an RGB string first (e.g., "255 0 0" or "255, 0, 0")
        if (isValidRGBString(colorName)) {
          const rgbValues = parseRGBString(colorName);
          if (rgbValues) {
            isValidFirstLineColor = true;
            // First-line color is handled by the paint setup ($.wipe(this.firstLineColor))
            // Just consume the token
            body = body.slice(1);
          }
        }
        // Check if it's a color name in cssColors (not just any function)
        else if (cssColors && cssColors[colorName]) {
          isValidFirstLineColor = true;
        }
        // Check if it's a color code (c0, c1, etc.)
        else if (colorName.match(/^c\d+$/)) {
          const colorIndex = parseInt(colorName.substring(1));
          if (staticColorMap[colorIndex]) {
            isValidFirstLineColor = true;
          }
        }
        // Check if it's a pattern code (p0, p1, etc.)
        else if (colorName.match(/^p\d+$/)) {
          const patternIndex = parseInt(colorName.substring(1));
          // p0 = rainbow, p1 = zebra
          if (patternIndex === 0 || patternIndex === 1) {
            isValidFirstLineColor = true;
          }
        }
        // Also check if it's a fade string directly (like "fade:initial-atom-background")
        else if (colorName.startsWith("fade:")) {
          // Validate the fade string by trying to parse it
          const fadeColors = this.parseFadeString(colorName);
          if (fadeColors && fadeColors.length >= 2) {
            isValidFirstLineColor = true;
          }
        }

        if (isValidFirstLineColor) {
          // First-line color is handled by the paint setup ($.wipe(this.firstLineColor))
          // Just consume the token so it doesn't get evaluated as a function call
          body = body.slice(1);
        }
      }
    }

    // Helper function to properly evaluate timing arguments
    const evaluateTimingArg = (arg, api, env) => {
      if (typeof arg === "number" || typeof arg === "boolean") {
        // Simple values should be returned directly
        return arg;
      } else if (typeof arg === "string" && /^".*"$/.test(arg)) {
        // Quoted strings should be returned as-is (without quotes)
        return arg.slice(1, -1);
      } else if (Array.isArray(arg) || (typeof arg === "string" && !/^".*"$/.test(arg))) {
        // Complex expressions need evaluation
        return this.fastEval(arg, api, env);
      } else {
        return arg;
      }
    };

    let result;

    // Process pending timing triggers (for repeating timers)
    if (this.pendingTimingTriggers && this.pendingTimingTriggers.size > 0) {
      const toTrigger = [];
      const toKeep = new Map();

      for (const [timingKey, pending] of this.pendingTimingTriggers) {
        pending.frameDelay--;
        if (pending.frameDelay <= 0) {
          // Trigger now
          toTrigger.push(pending);
        } else {
          // Keep waiting
          toKeep.set(timingKey, pending);
        }
      }

      this.pendingTimingTriggers = toKeep;

      // Trigger the pending timing expressions
      for (const pending of toTrigger) {
        this.markTimingTriggered(pending.head);
      }
    }

    // 🚨 PERFORMANCE: Track body processing frequency but allow complex programs
    if (this.perf.enabled && body.length > 0) {
      if (!this.perf.bodyProcessCount) this.perf.bodyProcessCount = 0;
      this.perf.bodyProcessCount++;
      if (this.perf.bodyProcessCount % 500 === 0) {
        console.warn(`🔥 BODY PROCESSING ${this.perf.bodyProcessCount} TIMES! Body length: ${body.length}`);
      }

      // Only stop in truly pathological cases
      if (!this.execution && this.perf.bodyProcessCount > 5000) {
        console.error(`🚨 PATHOLOGICAL BODY PROCESSING: ${this.perf.bodyProcessCount} calls! Likely infinite recursion.`);
        this.perf.bodyProcessCount = 0;
        this.perf.evalCallCount = 0;
        this.evalDepth = 0;
        return 0;
      }
    }

    for (let bodyIndex = 0; bodyIndex < body.length; bodyIndex++) {
      const item = body[bodyIndex];
      this.execution?.consume(item);
      // console.log("🥡 Processing item:", JSON.stringify(item), "type:", Array.isArray(item) ? "array" : typeof item);
      /*if (VERBOSE)*/ // console.log("🥡 Item:", item /*, "body:", body*/);

      // Handle optimized functions first
      if (item && typeof item === "object" && item.optimized) {
        perfStart("optimized-execution");

        // Track function call performance
        const optFuncStart = performance.now();
        result = item.func(api);
        const optFuncEnd = performance.now();
        this.trackFunction(`opt:${item.name || 'anonymous'}`, optFuncEnd - optFuncStart);

        perfEnd("optimized-execution");
        continue;
      }

      if (Array.isArray(item)) {
        // The first element indicates the function to call
        let [head, ...args] = item;

        // 🔗 Re-glue fade strings whose angle param tokenizes as a separate
        // sub-expression. The tokenizer breaks (wipe fade:colors:(frame)) into
        // ["fade:colors:", ["frame"]] because parens always end a token.
        // Detect "fade:" string ending in ":" followed by an s-expr / atom,
        // evaluate the expression, and append its value as the angle.
        if (args.length >= 2) {
          const reglued = [];
          for (let i = 0; i < args.length; i++) {
            const a = args[i];
            const next = args[i + 1];
            if (
              typeof a === "string" &&
              a.startsWith("fade:") &&
              a.endsWith(":") &&
              next !== undefined
            ) {
              let angleValue;
              try {
                if (Array.isArray(next)) {
                  angleValue = this.fastEval(next, api, env);
                } else if (typeof next === "number") {
                  angleValue = next;
                } else if (typeof next === "string") {
                  const num = parseFloat(next);
                  if (!isNaN(num) && /^-?\d+(?:\.\d+)?$/.test(next)) {
                    angleValue = num;
                  } else {
                    const expanded = this.expandFastMathMacros(next);
                    angleValue = Array.isArray(expanded)
                      ? this.fastEval(expanded, api, env)
                      : this.evaluate(next, api, env);
                  }
                } else {
                  angleValue = next;
                }
              } catch (e) {
                console.warn("Failed to evaluate fade angle expression:", next, e);
                angleValue = 0;
              }
              reglued.push(a + String(angleValue));
              i++; // consume next
              continue;
            }
            reglued.push(a);
          }
          args = reglued;
        }

        // Preprocess arguments to evaluate any fade strings
        args = args.map(arg => {
          if (typeof arg === "string" && arg.startsWith("fade:")) {
            // Parse and evaluate the fade string
            const fadeParts = arg.split(":");
            if (fadeParts.length >= 3) {
              const fadePrefix = fadeParts[0]; // "fade"
              const colors = fadeParts[1]; // "red-blue"
              const direction = fadeParts[2]; // "frame" or "30" or expression

              // Try to evaluate the direction part
              let evaluatedDirection = direction;
              try {
                // Check if it's already a number
                const numericValue = parseFloat(direction);
                if (!isNaN(numericValue)) {
                  evaluatedDirection = direction; // Keep as string for now
                } else {
                  // Try to evaluate as KidLisp expression/variable
                  let evalResult;

                  // Special handling for "frame" keyword
                  if (direction === "frame") {
                    evalResult = this.frameCount;
                  } else {
                    // Try expanding as fast math (e.g., "frame*80") before fallback
                    const expanded = this.expandFastMathMacros(direction);
                    if (Array.isArray(expanded)) {
                      evalResult = this.fastEval(expanded, api, env);
                    } else {
                      // Special handling for function names
                      const globalEnv = this.getGlobalEnv();
                      if (globalEnv[direction] && typeof globalEnv[direction] === "function") {
                        // It's a function, call it with the API
                        evalResult = globalEnv[direction](api, []);
                      } else {
                        // Try to evaluate as expression or variable
                        evalResult = this.evaluate(direction, api, env);
                      }
                    }
                  }

                  // Convert result to string for the fade string
                  evaluatedDirection = String(evalResult);
                }
              } catch (error) {
                console.warn("Failed to evaluate fade direction:", direction, error);
                evaluatedDirection = direction; // Fallback to original
              }

              // Return the evaluated fade string
              return `${fadePrefix}:${colors}:${evaluatedDirection}`;
            }
          }
          return arg; // Return argument unchanged if not a fade string
        });

        // 🎵 Handle integer timing: (0 ...), (1 ...), (2 ...), etc.
        // Also handle second timing: (1s ...), (2s ...), etc.
        if (typeof head === "number" && Number.isInteger(head)) {
          const frameDivisor = head + 1; // 0 = every frame, 1 = every 2nd frame, etc.
          if (this.frameCount % frameDivisor === 0) {
            this.markTimingTriggered(head.toString()); // Trigger blink for integer timing
            // Execute the timing arguments with proper context
            let timingResult;
            for (const arg of args) {
              timingResult = evaluateTimingArg(arg, api, env);
            }
            result = timingResult;
          }
          continue; // Skip normal function processing
        } else if (typeof head === "string" && /^\d*\.?\d+[s]!?$/.test(head)) {
          // Handle second-based timing like "0s", "1s", "2s", "5s", "1.5s", "0.3s"
          // Also handle instant trigger modifier like "0.25s!", "1s!", "2s!"

          // console.log(`⏰ TIMING DETECTED: ${head}, isTopLevel: ${isTopLevel}, args:`, args);

          // Note: We process timing expressions at any level in embedded layers, 
          // but only top-level timers get immediate first execution

          const hasInstantTrigger = head.endsWith("!");
          const timeString = hasInstantTrigger ? head.slice(0, -1) : head;
          const seconds = parseFloat(timeString.slice(0, -1)); // Remove 's' and parse as float

          if (seconds === 0) {
            // 0s = every frame (no timing restriction)
            this.markTimingTriggered(head); // Trigger blink
            this.markDelayTimerActive(head); // Mark as active for display period
            let timingResult;
            for (const arg of args) {
              timingResult = evaluateTimingArg(arg, api, env);
            }
            result = timingResult;
          } else if (seconds < 0.016) {
            // For very small intervals (less than ~60fps), limit to 60fps max to prevent excessive triggering
            const minInterval = 0.016; // ~16ms, roughly 60fps
            const clockResult = api.clock.time();
            if (!clockResult) continue;

            const currentTimeMs = clockResult.getTime ? clockResult.getTime() : Date.now();
            const currentTime = currentTimeMs / 1000;
            const timingKey = head + "_" + args.length;

            if (!this.lastSecondExecutions.hasOwnProperty(timingKey)) {
              this.lastSecondExecutions[timingKey] = currentTime;
            } else {
              const lastExecution = this.lastSecondExecutions[timingKey];
              const diff = currentTime - lastExecution;

              if (diff >= minInterval) {
                this.lastSecondExecutions[timingKey] = currentTime;
                this.markTimingTriggered(head);
                this.markDelayTimerActive(head); // Mark as active for display period
                let timingResult;
                for (const arg of args) {
                  timingResult = evaluateTimingArg(arg, api, env);
                }
                result = timingResult;
              }
            }
          } else {
            const clockResult = api.clock.time(); // Get time (should be simulation time for deterministic rendering)
            if (!clockResult) continue;

            // Convert Date object to milliseconds, then to seconds
            // In simulation mode, this should be deterministic time based on frame number
            const currentTimeMs = clockResult.getTime
              ? clockResult.getTime()
              : Date.now();
            const currentTime = currentTimeMs / 1000; // Convert to seconds (keep as float)

            // DEBUG: Log simulation time for 0.3s expressions
            // if (head === "0.3s") {
            //   console.log(`🔍 TIMING DEBUG: ${head} - simulation currentTime=${currentTime.toFixed(3)}s`);
            // }

            // Create a unique key for this timing expression - use simpler key generation
            const timingKey = head + "_" + args.length;
            // Timing check debug log removed for performance

            // Initialize lastExecution to current time if not set
            if (!this.lastSecondExecutions.hasOwnProperty(timingKey)) {
              this.lastSecondExecutions[timingKey] = currentTime;

              // First-line timer rule: If this is the first expression (bodyIndex === 0),
              // execute it immediately on the first frame
              if (bodyIndex === 0) {
                // Mark timing as triggered for blink effect
                this.markTimingTriggered(head);
                this.markDelayTimerActive(head);

                // Execute immediately
                const wasInEmbedPhase = this.inEmbedPhase;
                this.inEmbedPhase = true;

                let timingResult;
                for (const arg of args) {
                  timingResult = this.fastEval(arg, api, env);
                }

                this.inEmbedPhase = wasInEmbedPhase;
                result = timingResult;
                continue; // Skip normal timing logic for this first execution
              }
            }

            {
              // Normal timing logic for subsequent calls
              const lastExecution = this.lastSecondExecutions[timingKey];
              const diff = currentTime - lastExecution;

              // DEBUG: Log timing calculations for 0.3s expressions
              // if (head === "0.3s") {
              //   console.log(`🔍 TIMING DEBUG: ${head} - currentTime=${currentTime.toFixed(3)}s, lastExecution=${lastExecution.toFixed(3)}s, diff=${diff.toFixed(3)}s, needed=${seconds}s`);
              // }

              // Add small tolerance for floating-point precision issues
              // Use a 5ms tolerance to prevent rapid fire due to precision errors
              const tolerance = 0.005; // 5 milliseconds in seconds
              const adjustedSeconds = Math.max(seconds, tolerance);

              // Fire on ABSOLUTE interval boundaries (synced UTC) rather than a
              // load-relative delta, so periodic statement timers are phase-locked
              // across clients and aligned with (clock …) + (Ns…) cycles.
              const crossedBoundary =
                Math.floor(currentTime / adjustedSeconds) !==
                Math.floor(lastExecution / adjustedSeconds);
              if (crossedBoundary) {
                this.lastSecondExecutions[timingKey] = currentTime;                // console.log(`⏰ TIMING EXECUTE: ${head} executing after ${diff}s (needed ${adjustedSeconds}s)`);

                // Mark timing as triggered for blink effect first
                this.markTimingTriggered(head); // Trigger blink
                this.markDelayTimerActive(head); // Mark as active for display period

                // Execute immediately - no setTimeout needed for frame-based timing!
                // console.log(`🔥 TIMING EXECUTION: ${head} starting with args:`, args);
                // console.log(`🔥 TIMING CONTEXT: isEmbeddedContext=${this.isEmbeddedContext}, inEmbedPhase=${this.inEmbedPhase}`);

                // Preserve embedded context for timing execution
                const wasInEmbedPhase = this.inEmbedPhase;
                this.inEmbedPhase = true; // Force embed phase during timing execution

                let timingResult;
                for (const arg of args) {
                  // console.log(`🔥 TIMING ARG: evaluating`, arg);
                  timingResult = this.fastEval(arg, api, env);
                  // console.log(`🔥 TIMING ARG RESULT:`, timingResult);
                }

                // Restore previous embed phase
                this.inEmbedPhase = wasInEmbedPhase;
                // console.log(`🔥 TIMING EXECUTION: ${head} completed`);

                // Return the result directly instead of placeholder
                result = timingResult;
              }
            }
          }
          continue; // Skip normal function processing
        } else if (
          typeof head === "string" &&
          /^\d*\.?\d+[s]\.\.\.?$/.test(head)
        ) {
          // Handle timed iteration like "1s...", "2s...", "1.5s..."

          // ✅ Allow timing expressions to work both at top-level and as function arguments

          // Keep the synced offset fresh even for timer-only pieces (no melody),
          // so `Ns…` cycles are globally phase-locked too.
          this._syncClock(api);

          // Interval in seconds via the timing meta (s / f units).
          const _meta = this.parseTimingTokenMeta(head);
          const seconds = _meta ? _meta.intervalMs / 1000 : parseFloat(head);

          // Time base = the global synced AC clock (this._now()) so cycles are
          // phase-locked across clients and aligned with (clock …) notes. Honor
          // simulation time for headless rendering.
          const currentTimeMs = this.getSimulationTime ? this.getSimulationTime() : this._now();
          const currentTime = currentTimeMs / 1000; // seconds (float)

          // Create a unique key for this timed iteration expression - use simpler key generation
          const timingKey = head + "_" + args.length;

          // Initialize timing tracking if not set
          if (!this.lastSecondExecutions.hasOwnProperty(timingKey)) {
            // Initialize timing state
            this.lastSecondExecutions[timingKey] = currentTime;
            // Initialize sequence counter for this timed iteration
            if (!this.sequenceCounters) {
              this.sequenceCounters = new Map();
            }
            this.sequenceCounters.set(timingKey, 0);

            // Only mark as triggered for immediate execution if this is the first expression
            if (bodyIndex === 0) {
              // Schedule the blink trigger after a delay to let syntax highlighting show
              if (!this.pendingTimingTriggers) {
                this.pendingTimingTriggers = new Map();
              }
              this.pendingTimingTriggers.set(timingKey, {
                frameDelay: 2, // Wait 2 frames before triggering
                head: head
              });
            }
          }

          const lastExecution = this.lastSecondExecutions[timingKey];
          const diff = currentTime - lastExecution;

          // UTC-ABSOLUTE cycling: the active index comes straight from the synced
          // global clock, so cycles land on absolute wall-clock seconds —
          // phase-locked across clients and aligned with (clock …) notes (1s = 1
          // beat = 1 plain note). No first-eval drift.
          const intervalMs = seconds * 1000;
          const absIndex =
            intervalMs > 0 && args.length > 0
              ? ((Math.floor(currentTimeMs / intervalMs) % args.length) + args.length) % args.length
              : 0;
          // Detect a tick (index changed) for the red blink effect.
          if (this.sequenceCounters.get(timingKey) !== absIndex) {
            this.markTimingTriggered(head);
            this.sequenceCounters.set(timingKey, absIndex);
            this.lastSecondExecutions[timingKey] = currentTime;
          }

          // Always return the current item (not just when advancing)
          if (args.length > 0) {
            const currentIndex = absIndex;

            // 🐛 DEBUG: Log timing execution details for debugging zoom issues
            if (head === "0.1s" && args.some(arg =>
              (Array.isArray(arg) && arg[0] === "zoom") ||
              (typeof arg === "string" && arg.includes("zoom"))
            )) {
              console.log(`⏰ DEBUG TIMER [${head}]: executing arg ${currentIndex} of ${args.length}`, {
                timingKey,
                currentIndex,
                selectedArg: args[currentIndex],
                allArgs: args,
                timeDiff: diff,
                secondsRequired: seconds,
                shouldAdvance: diff >= seconds
              });
            }

            // Track the active timing expression for syntax highlighting
            this.activeTimingExpressions.set(timingKey, {
              currentIndex,
              totalArgs: args.length,
              timingToken: head,
              args: args
            });

            // Signal syntax highlighting for timing expressions
            for (let i = 0; i < args.length; i++) {
              const color = i === currentIndex ? "olive" : "255,255,255,0"; // Active: olive, Inactive: transparent
              this.signalSyntaxHighlight(args[i], color);
            }

            // Store the current timing context for embed functions to access
            this.currentTimingContext = {
              timingKey,
              currentIndex,
              totalArgs: args.length,
              args: args,
              selectedArg: args[currentIndex] // Add the currently selected argument for easy comparison
            };

            // Evaluate the selected argument instead of just returning it
            const selectedArg = args[currentIndex];

            // Timing sequences work correctly now

            // For timing expressions, handle bare strings as potential function calls
            let result;
            if (typeof selectedArg === "string") {
              // Check if it's a quoted string literal and return it without quotes
              if (selectedArg.startsWith('"') && selectedArg.endsWith('"')) {
                result = selectedArg.slice(1, -1); // Remove quotes and return as literal string
              }
              // Check if it's a fade string and handle it specially
              else if (selectedArg.startsWith("fade:")) {
                // Parse and evaluate the fade string
                const fadeParts = selectedArg.split(":");
                if (fadeParts.length >= 3) {
                  // fade:colors:direction format
                  const fadePrefix = fadeParts[0]; // "fade"
                  const colors = fadeParts[1]; // "red-blue"
                  const direction = fadeParts[2]; // "frame" or "30" or expression

                  // Try to evaluate the direction part
                  let evaluatedDirection = direction;
                  try {
                    // Check if it's already a number
                    const numericValue = parseFloat(direction);
                    if (!isNaN(numericValue)) {
                      evaluatedDirection = direction; // Keep as string for now
                    } else {
                      // Try to evaluate as KidLisp expression/variable
                      let evalResult;

                      // Try expanding as fast math (e.g., "frame*80") before fallback
                      const expanded = this.expandFastMathMacros(direction);
                      if (Array.isArray(expanded)) {
                        evalResult = this.fastEval(expanded, api, env);
                      } else {
                        // Special handling for function names like "frame"
                        const globalEnv = this.getGlobalEnv();
                        if (globalEnv[direction] && typeof globalEnv[direction] === "function") {
                          // It's a function, call it with the API
                          evalResult = globalEnv[direction](api, []);
                        } else {
                          // Try to evaluate as expression or variable
                          evalResult = this.evaluate(direction, api, env);
                        }
                      }

                      // Convert result to string for the fade string
                      evaluatedDirection = String(evalResult);
                    }
                  } catch (error) {
                    console.warn("Failed to evaluate fade direction:", direction, error);
                    evaluatedDirection = direction; // Fallback to original
                  }

                  // Reconstruct the fade string with evaluated direction
                  const evaluatedFadeString = `${fadePrefix}:${colors}:${evaluatedDirection}`;

                  // Call ink() with the evaluated fade string
                  if (api.ink && typeof api.ink === "function") {
                    api.ink(evaluatedFadeString);
                    result = evaluatedFadeString;
                  } else {
                    result = evaluatedFadeString;
                  }
                } else {
                  // fade:colors format (no direction) - just pass through
                  if (api.ink && typeof api.ink === "function") {
                    api.ink(selectedArg);
                    result = selectedArg;
                  } else {
                    result = selectedArg;
                  }
                }
              } else {
                // Try to evaluate as a function call first (for CSS colors)
                const globalEnv = this.getGlobalEnv();
                if (globalEnv[selectedArg] && typeof globalEnv[selectedArg] === "function") {
                  result = globalEnv[selectedArg](api, []);
                } else {
                  result = this.evaluate(selectedArg, api, env);
                }
              }
            } else if (typeof selectedArg === "number") {
              // Numbers should be returned directly without evaluation
              result = selectedArg;
            } else {
              // Evaluate the selected argument - this should return the actual value
              result = this.evaluate(selectedArg, api, env);

              // IMPORTANT: Make sure we return a valid value, not undefined
              if (result === undefined || result === null) {
                result = selectedArg;
              }
            }

            // Clear timing context after evaluation
            this.currentTimingContext = null;

            // Timing results work correctly now

            // IMPORTANT: Return result if this is the only expression being evaluated (function argument context)
            // Otherwise, store result and continue processing for top-level timing expressions
            if (body.length === 1) {
              // Single expression context - return the result (likely function argument)
              return result;
            }
            // Multiple expressions context - continue processing
          }

          continue; // Skip normal function processing
        }

        // const colon = head.split(":")[1]; // TODO: Take into account colon param / work it in.

        // Make sure head exists and re-evaluate or iterate if not a string.
        if (!existing(head)) {
          return this.evalNotFound(head);
        }

        if (Array.isArray(head)) {
          const evaledHead = this.evaluate([head], api, env);
          const newEval = [evaledHead, ...args];
          result = this.evaluate([newEval], api, env);
          continue;
        }

        if (typeof head !== "string" && head?.iterable) {
          result = this.iterate(head, api, args, env);
          continue;
        }

        // Parse the head string splitting on dots and colons.
        if (typeof head !== "string") {
          // If head is not a string, it might be a number or other value
          // Convert to string or handle appropriately
          head = String(head);
        }

        let splitHead = [];
        let colon = null;

        // Special handling for ... function name to avoid dot splitting
        if (head === "..." || head === "..") {
          // Don't split these special function names

          colon = head.includes(":") ? head.split(":")[1] : null;
          head = head.split(":")[0];
        } else {
          splitHead = head.split(".");
          head = splitHead[0];

          const colonSplit = head.split(":");
          head = colonSplit[0];
          colon = colonSplit[1]; // Will be incorporated in globalEnv api.
        }

        // if (head === "box") {
        //  console.log("🧕 Head:", head);
        // }

        // Check if the function requires recursive evaluation
        if (head === "now" || head === "def" || head === "die")
          args[0] = `"${args[0]}"`; // Pre-wrap the first arg as a string.

        // 🎨 Handle #code as shorthand for (stamp #code ...)
        if (typeof head === "string" && head.startsWith("#") && /^#[0-9A-Za-z]{1,8}$/.test(head)) {
          // Transform (#code x y scale) into (stamp #code x y scale)
          args = [head, ...args]; // Move #code to args
          head = "stamp"; // Change function to stamp
        }

        // Use optimized function resolution
        const resolved = this.resolveFunction(head, api, env);

        // Debug logging for zoom specifically
        if (head === "zoom") {
          // console.log("🎯 About to resolve zoom function");
          // console.log("🎯 Head after processing:", head);
          // console.log("🎯 Args:", args);
          // console.log("🎯 Resolved result:", resolved);
        }

        // console.log(`🔍 Function resolution for "${head}":`, resolved?.type, typeof resolved?.value);
        if (head === "-1" || head === "1") {
          console.log(`🚨 CRITICAL: Trying to resolve number "${head}" as function!`);
          console.trace('Stack trace for number resolution:');
        }

        if (resolved) {
          const { type, value } = resolved;

          // Debug logging for zoom function specifically
          if (head === "zoom") {
            // console.log("🎯 Zoom function resolved:", { type, valueType: typeof value });
          }

          // Debug logging for scroll function specifically
          if (head === "scroll") {
            // console.log("📜 Scroll function resolved:", { type, valueType: typeof value });
          }

          switch (type) {
            case "local":
              perfStart(`local-${head}`);
              if (VERBOSE)
                console.log("😫 Local definition found!", head, value);
              if (value.iterable) {
                result = this.iterate(value, api, args, env);
              } else {
                result = value;
              }
              perfEnd(`local-${head}`);
              break;

            case "env":
              perfStart(`env-${head}`);
              if (value.iterable) {
                result = this.iterate(value, api, args, env);
              } else {
                result = value;
              }
              perfEnd(`env-${head}`);
              break;

            case "global":
              // Handle global environment functions
              if (typeof value === "function" || typeof value === "object") {
                let processedArgs;
                // Functions that don't need argument evaluation
                if (
                  // The voices: their first argument is a NOTE and must arrive
                  // unevaluated, because `c4` is also a color. They evaluate their
                  // own numeric args (see numArg above).
                  head === "pluck" ||
                  head === "bell" ||
                  head === "sub" ||
                  head === "flute" ||
                  head === "hat" ||
                  head === "voice" ||
                  head === "later" ||
                  head === "tap" ||
                  head === "draw" ||
                  head === "lift" ||
                  head === "if" ||
                  head === "not" ||
                  head === ">" ||
                  head === "<" ||
                  head === "=" ||
                  head === "net" ||
                  head === "source" ||
                  head === "choose" ||
                  head === "?" ||
                  head === "repeat" ||
                  head === "once" ||
                  head === "hop" ||
                  head === "delay" ||
                  head === "trans" ||
                  head === "jump" ||
                  head === "pool" || head === "spawn" || head === "each" || head === "alive" || head === "empty" || head === "rank" || head === "kernel" || head === "run" || head === "gpu" ||
                  head === "hum" || head === "tune" || head === "hush" || head === "key" || head === "pad" || head === "mesh" ||
                  (head === "shape" && args.length === 1 && typeof args[0] === "string" && this.pools?.has(args[0]))
                ) {
                  processedArgs = args;
                } else {
                  // Use fast evaluation for arguments with current local environment
                  processedArgs = args.map((arg, index) => {
                    // Handle context-aware randomization for ?
                    if (arg === "?") {
                      return this.contextAwareRandom(head, index, api);
                    }

                    if (
                      Array.isArray(arg) ||
                      (typeof arg === "string" && !/^".*"$/.test(arg))
                    ) {
                      // Check if this is a timing expression that needs full evaluation
                      if (Array.isArray(arg) && arg.length > 0 &&
                        typeof arg[0] === "string" && /^\d*\.?\d+[s]\.\.\.?$/.test(arg[0])) {
                        // Use full evaluation for timing expressions
                        const result = this.evaluate([arg], api, this.localEnv);
                        return result;
                      } else {
                        const result = this.fastEval(arg, api, this.localEnv);
                        return result;
                      }
                    } else {
                      return arg;
                    }
                  });
                }

                if (splitHead[1]) {
                  result = getNestedValue(value, item[0])(api, processedArgs);
                } else {
                  // Debug logging for zoom execution
                  if (head === "zoom") {
                    // console.log("🚀 Executing global zoom function with args:", processedArgs);
                  }
                  // Debug logging for suck execution
                  if (head === "suck") {
                    // console.log("🌪️ Executing global suck function with args:", processedArgs);
                  }

                  // Track function call performance
                  const funcStart = performance.now();
                  result = value(api, processedArgs, env, colon);
                  const funcEnd = performance.now();
                  this.trackFunction(head, funcEnd - funcStart);
                  if (result?.iterable) {
                    result = this.iterate(result, api, args, env);
                    continue;
                  }
                }
              } else {
                result = value;
              }
              break;

            case "globalDef":
              // User-defined functions - use fast evaluation for arguments
              const evaluatedArgs = args.map((arg) =>
                Array.isArray(arg) ||
                  (typeof arg === "string" && !/^".*"$/.test(arg))
                  ? this.fastEval(arg, api, this.localEnv)
                  : arg,
              );

              // Track function call performance
              const userFuncStart = performance.now();
              result =
                Array.isArray(value) || value.body
                  ? this.evaluate(value, api, this.localEnv, evaluatedArgs)
                  : value;
              const userFuncEnd = performance.now();
              this.trackFunction(`user:${head}`, userFuncEnd - userFuncStart);
              break;

            case "api":
              // API functions - use fast evaluation for arguments
              const apiArgs = args.map((arg) =>
                Array.isArray(arg) ||
                  (typeof arg === "string" && !/^".*"$/.test(arg))
                  ? this.fastEval(arg, api, this.localEnv)
                  : arg,
              );

              // Debug logging for zoom API execution
              if (head === "zoom") {
                // console.log("🚀 Executing API zoom function with args:", apiArgs);
                // console.log("🚀 API zoom function:", typeof value, value.toString().substring(0, 100));
              }

              // Debug logging for scroll API execution  
              if (head === "scroll") {
                // console.log("📜 Executing API scroll function with args:", apiArgs);
                // console.log("📜 API scroll function:", typeof value, value.toString().substring(0, 100));
              }

              // Track function call performance
              const apiFuncStart = performance.now();
              result = value(...apiArgs);
              const apiFuncEnd = performance.now();
              this.trackFunction(`api:${head}`, apiFuncEnd - apiFuncStart);
              break;

            case "cache":
              // Cached function calls (like $pie) - use fast evaluation for arguments
              const cacheArgs = args.map((arg) =>
                Array.isArray(arg) ||
                  (typeof arg === "string" && !/^".*"$/.test(arg))
                  ? this.fastEval(arg, api, this.localEnv)
                  : arg,
              );
              result = value(api, cacheArgs);
              break;
          }
        } else {
          // KidLisp-only console: flag unknown words like (scrl 50)
          // (This is intentionally scoped to function heads; variable lookups are handled elsewhere.)
          if (
            typeof head === "string" &&
            validIdentifierRegex.test(head) &&
            head !== "fps" &&
            !this.unknownWordsLogged?.has(head)
          ) {
            this.unknownWordsLogged?.add(head);
            // Include embedded source ID if this is from an embedded piece
            const sourcePrefix = this.embeddedSourceId ? `[$${this.embeddedSourceId}] ` : '';
            const msg = `❌ ${sourcePrefix}Unknown KidLisp word: ${head}`;
            
            // Try to find location in source
            let loc = null;
            if (this.currentSource && typeof this.currentSource === "string") {
              // Search for the word in source (word boundary match)
              const regex = new RegExp(`\\b${head}\\b`);
              const match = this.currentSource.match(regex);
              if (match) {
                const offset = this.currentSource.indexOf(match[0]);
                if (offset >= 0) {
                  loc = kidlispOffsetToLineCol(this.currentSource, offset);
                }
              }
            }
            
            if (isKidlispConsoleEnabled()) {
              postKidlispConsole("error", msg, { kind: "unknown-word", loc, embeddedSource: this.embeddedSourceId });
            }
            console.error(msg);
          }

          // console.log(
          //   "⛔ No match found for:",
          //   head,
          //   "localEnv:",
          //   this.localEnv,
          // );
          if (Array.isArray(head)) {
            if (VERBOSE) console.log("Environment:", this.localEnv);
            result = this.evaluate(head, api, this.localEnv);
          } else {
            result = this.evalNotFound(head, api, this.localEnv);
          }
        }
      } else {
        // Handle simple variable lookups and expressions
        let root, tail;
        if (typeof item === "string") {
          [root, tail] = item.split(".");
        }

        if (!Array.isArray(env) && existing(env?.[root])) {
          result = getNestedValue(env, item);
        } else {
          // Use fast evaluation for simple cases
          result = this.fastEval(item, api, env);

          // If fast eval returned the original item, it wasn't found
          if (result === item) {
            if (Array.isArray(item)) {
              result = this.evaluate(item, api, env);
            } else if (typeof item === "string" && item.includes(":")) {
              // Handle colon syntax for bare strings like "cube:0"
              const colonSplit = item.split(":");
              const head = colonSplit[0];
              const colon = colonSplit[1];

              // Look up the function and call it with the colon parameter
              const globalEnv = this.getGlobalEnv();
              if (globalEnv[head] && typeof globalEnv[head] === "function") {
                result = globalEnv[head](api, [], env, colon);
              } else {
                result = this.evalNotFound(item, api, env);
              }
            } else {
              result = this.evalNotFound(item, api, env);
            }
          }
        }
      }
    }

    // Restore previous local environment if we were in a function
    if (parsed.body) {
      this.localEnvLevel -= 1;
      this.localEnv = this.localEnvStore[this.localEnvLevel] || {};
    }

    // Clear KidLisp context
    if (api.clearKidLispContext) {
      api.clearKidLispContext();
    }

    // Clear timing context to prevent leakage between evaluations
    this.currentTimingContext = null;

    // � PERFORMANCE: Cache the result if we created a cache key
    if (cacheKey && this.frameCache && result !== undefined) {
      this.frameCache.set(cacheKey, result);
    }

    // 📊 Execution trace exit
    if (tracing) traceExit(parsed, result);

    // 🚨 RECURSION LIMITER: Decrement depth counter
    this.evalDepth--;

    // 🔍 DEBUG: Track completion of expensive evaluations
    const evalTime = performance.now() - evalStart.time;
    if (shouldLog && evalTime > 1) {
      // console.log(`🐌 EVAL END: ${Array.isArray(parsed) ? parsed[0] : 'primitive'} took ${evalTime.toFixed(2)}ms`);
    }

    // 🔍 PERFORMANCE DEBUG: Log completion of slow operations
    if (shouldLog && perfTimer) {
      const totalTime = performance.now() - perfTimer;
      if (totalTime > 5.0) {  // Only log operations taking more than 5ms
        const exprName = Array.isArray(parsed) ?
          `${parsed[0]}${parsed.length > 1 ? '(...)' : ''}` :
          String(parsed).substring(0, 20);
        // console.log(`🔍 EVAL END: ${exprName} took ${totalTime.toFixed(2)}ms`);
      }
    }

    perfEnd("evaluate-total");
    this.endTiming('evaluate', evalStart);
    return result;
  }

  evalNotFound(expression, api, env) {
    if (typeof expression !== "string") {
      // console.log("🤖 Expression:", expression);
      return expression; // Return numbers.
    } else {
      // Check if this is the fps command that's not implemented
      if (expression === "fps") {
        // console.log("⚠️ FPS command called but not implemented - ignoring");
        return "fps"; // Return the string to indicate it was processed
      }
      // console.log("🤖 Attempting JavaScript expression evaluation:", expression);
    }

    // A quoted value returned by a form (e.g. an if branch) is literal.
    // In particular, clock instrument names inside braces are not variables.
    if (expression.startsWith('"') && expression.endsWith('"')) return unquoteString(expression);

    // Auto-handle painting short-code atoms (e.g., `#qkm`) as implicit stamps
    // so that bare `#qkm` in a KidLisp body is equivalent to (stamp #qkm).
    if (typeof expression === 'string' && expression.startsWith('#')) {
      // Validate it looks like a short painting code (1-8 alnum chars after #)
      if (/^#[0-9A-Za-z]{1,8}$/.test(expression)) {
        const globalEnv = this.getGlobalEnv();
        if (globalEnv && typeof globalEnv.stamp === 'function') {
          try {
            // Call stamp with just the code; stamp/graph will handle undefined x/y defaults
            return globalEnv.stamp(api, [expression], env);
          } catch (err) {
            console.warn('⚠️ auto-stamp failed for', expression, err);
            // fall through to normal handling
          }
        }
      }
    }

    // Check if this is a timing expression like "1.5s" or "2s..." before processing as identifier
    if (/^\d*\.?\d+[s]\.\.\.?$/.test(expression)) {
      // This is a timing expression, evaluate it properly as an array
      return this.evaluate([expression], api, env);
    }

    // Check if this is a simple function identifier that can be auto-called
    if (validIdentifierRegex.test(expression)) {
      const globalEnv = this.getGlobalEnv();

      // Check if the identifier exists as a function in the global environment
      if (
        globalEnv[expression] &&
        typeof globalEnv[expression] === "function"
      ) {
        // Auto-call the function with no arguments
        return globalEnv[expression](api, [], env);
      }

      // Check if it exists in the API
      if (api[expression] && typeof api[expression] === "function") {
        return api[expression]();
      }
    }

    // 📖 Identifiers can only start with a letter a-z or A-Z and cannot
    //    include mathematical operators but can include underscores or
    //    digits after the first character

    // Parse the expression to extract identifiers.
    const identifiers = expression.match(identifierRegex) || [];

    // Get global environment for this instance
    const globalEnv = this.getGlobalEnv();

    // Evaluate identifiers by running this.evaluate([id], api, env);
    identifiers.forEach((id) => {
      // Skip 's' if it appears to be part of a timing expression
      if (id === 's' && /\d+\.?\d*s/.test(expression)) {
        return; // Skip this identifier as it's part of a timing expression
      }

      // Use fast evaluation for identifier lookup
      let value = this.fastEval(id, api, env);

      if (value === id) {
        // Variable not found, try to get it from global environment
        // console.warn("❗ Identifier not found:", id);
        value = 0;
      }

      // Replace any identifiers and cancel out prefixed double negatives.
      expression = expression.replace(new RegExp(`\\b${id}\\b`, "g"), value);
    });

    // Handle cases where the expression might still contain timing patterns after identifier replacement
    // Replace timing patterns like "1.5s" with valid JavaScript (though this is a fallback)
    expression = expression.replace(/(\d+\.?\d*)s/g, '$1');

    try {
      const compute = new Function(`return ${expression};`);
      const result = compute();
      // console.log("Evaluated result:", result);
      return result;
    } catch (error) {
      console.warn("❗ Failed to evaluate expression:", expression, error.message);
      return 0; // Return default value instead of throwing
    }
  }

  // Loop over an iterable.
  iterate(iterable, api, args, outerEnv) {
    // console.log("Iterable:", iterable);
    iterable.data.forEach((item, index) => {
      const env = { ...outerEnv };
      // Make the list item available in the local environment.
      env.index = index;
      env.item = item;
      if (Array.isArray(item)) item = { iterable: true, data: item.slice() };
      env.data = item;
      // console.log("🔢 Index:", index, "Item:", item, "Env:", env);
      // Execute any provided function argument on each item.
      args.forEach((arg) => {
        if (typeof arg === "number" || typeof arg === "boolean") {
          return arg;
        } else if (typeof arg === "string" && /^".*"$/.test(arg)) {
          return arg.slice(1, -1);
        } else if (Array.isArray(arg) || (typeof arg === "string" && !/^".*"$/.test(arg))) {
          return this.fastEval(arg, api, env);
        } else {
          return arg;
        }
      });
    });
    return iterable;
  }

  // Syntax highlighting methods for HUD integration

  // Initialize syntax highlighting for a kidlisp source
  initializeSyntaxHighlighting(source) {
    this.syntaxHighlightSource = source;
    this.expressionPositions = this.mapExpressionsToPositions(source);
    this.executionHistory = [];
    this.currentlyHighlighted.clear();
  }

  // Map parsed expressions to their positions in the source code
  mapExpressionsToPositions(source) {
    const positions = [];
    let charIndex = 0;

    // Process the entire source as one string to handle multi-line expressions
    let i = 0;
    while (i < source.length) {
      if (source[i] === "(") {
        const exprStart = charIndex + i;
        let depth = 1;
        let j = i + 1;

        // Find matching closing paren, handling multi-line expressions
        while (j < source.length && depth > 0) {
          if (source[j] === "(") depth++;
          else if (source[j] === ")") depth--;
          j++;
        }

        if (depth === 0) {
          const exprEnd = charIndex + j;
          const exprText = source.substring(i, j);

          // Only add top-level expressions to avoid overlaps
          const isNested = positions.some(pos =>
            exprStart > pos.start && exprStart < pos.end
          );

          if (!isNested) {
            positions.push({
              start: exprStart,
              end: exprEnd,
              text: exprText,
              isExpression: true,
            });
          }

          i = j; // Skip past this expression
        } else {
          i++; // Unmatched opening paren, move forward
        }
      } else {
        i++;
      }
    }

    return positions;
  }

  // Mark an expression as currently executing
  markExpressionExecuting(expr) {
    const now = performance.now();
    this.currentExecutingExpression = expr;
    this.lastExecutionTime = now;

    // Add to execution history for flash effect
    this.executionHistory.push({
      expression: expr,
      timestamp: now,
      type: "execution",
    });

    // Keep history limited to recent items
    if (this.executionHistory.length > 50) {
      this.executionHistory = this.executionHistory.slice(-25);
    }
  }

  // Generate colored syntax highlighting string for HUD using proper tokenization
  buildColoredKidlispString() {
    if (!this.syntaxHighlightSource) return "";

    try {
      // Tokenize the source code for proper syntax highlighting
      const tokens = tokenize(this.syntaxHighlightSource);

      if (tokens.length === 0) {
        return `\\white\\${this.syntaxHighlightSource}`;
      }

      // Build colored string by finding each token in the original source and preserving whitespace
      let result = "";
      let sourceIndex = 0;
      let lastColor = null;

      for (let i = 0; i < tokens.length; i++) {
        let token = tokens[i];
        
        // Check if this token is a fastmath expression like "frame*3"
        const fastMathMatch = token.match(/^(\w+)\s*([+\-*/%])\s*(\w+|\d+(?:\.\d+)?)$/);
        if (fastMathMatch) {
          const [, left, op, right] = fastMathMatch;
          
          // Find the full token in the original source
          const tokenIndex = this.syntaxHighlightSource.indexOf(token, sourceIndex);
          if (tokenIndex !== -1) {
            // Add any whitespace before the token
            const whitespace = this.syntaxHighlightSource.substring(sourceIndex, tokenIndex);
            result += whitespace;
            
            // Color each part of the fastmath expression
            const leftColor = this.getTokenColor(left, [left, op, right], 0);
            const opColor = this.getTokenColor(op, [left, op, right], 1);
            const rightColor = this.getTokenColor(right, [left, op, right], 2);
            
            result += `\\${leftColor}\\${left}`;
            result += `\\${opColor}\\${op}`;
            result += `\\${rightColor}\\${right}`;
            
            lastColor = rightColor;
            sourceIndex = tokenIndex + token.length;
          }
          continue; // Skip normal token processing
        }
        
        const color = this.getTokenColor(token, tokens, i);

        // Safety check: ensure color is defined
        if (!color) {
          console.warn(`⚠️ getTokenColor returned undefined for token:`, token, `at index:`, i, "surrounding tokens:", tokens[i-1] || "START", "->", token, "->", tokens[i+1] || "END");
          continue; // Skip this token if color is undefined
        }

        // Find the token in the original source starting from our current position
        const tokenIndex = this.syntaxHighlightSource.indexOf(token, sourceIndex);

        if (tokenIndex !== -1) {
          // Add any whitespace/formatting between the last token and this one
          const whitespace = this.syntaxHighlightSource.substring(sourceIndex, tokenIndex);
          result += whitespace;

          // Special handling for a melody argument after (melody …) / (clock …):
          // color each note via the shared highlighter (same as clock.mjs).
          // Works for a QUOTED string ("ceg dfa") AND for BARE, unquoted note
          // tokens (cdefgabagfed) — including parallel bare tracks, by walking
          // back over earlier bare tracks to the melody/clock head.
          const NOTEISH = /^[A-Za-z0-9#.,'^+\-{}\[\]>_~|]+$/;
          const isQuoted =
            token.length >= 2 &&
            (token[0] === '"' || token[0] === "'") &&
            token[token.length - 1] === token[0];
          const looksLikeNotes =
            /[a-gA-G]/.test(token) &&
            NOTEISH.test(token) &&
            !/^-?\d*\.?\d+$/.test(token);
          const melodyHeadBefore = () => {
            let j = i - 1;
            while (j >= 0) {
              const t = tokens[j];
              if (t === "melody" || t === "clock") return true;
              // step over earlier bare note tracks so parallel tracks all light up
              if (/[a-gA-G]/.test(t) && NOTEISH.test(t) && !/^-?\d*\.?\d+$/.test(t)) {
                j--;
                continue;
              }
              return false;
            }
            return false;
          };
          const isMelodyArg = (isQuoted || looksLikeNotes) && melodyHeadBefore();
          if (isMelodyArg) {
            const inner = isQuoted ? token.slice(1, -1) : token;
            const quoteColor = color || "yellow";
            // Try the exact token, then the whole registered melody string (bare
            // parallel tracks register under the space-joined key).
            const state =
              this.melodyByString?.get(inner) || null;
            const coloredInner = buildColoredMelodyString(inner, state, {
              now: this._now(),
              timingHasStarted: !!(state && state.isPlaying),
              recentlyMutated: this.melodyRecentlyMutated || { noteIndex: -1, trackIndex: -1 },
              mutationFlash: { active: false },
              specialCharFlash: false,
              triggeredAsteriskPositions: [],
              getStampleStatus: () => null,
            });
            if (isQuoted) {
              const q = token[0];
              result += `\\${quoteColor}\\${q}${coloredInner}\\${quoteColor}\\${q}`;
            } else {
              result += coloredInner;
            }
            lastColor = null; // reset so the next token re-emits its color
            sourceIndex = tokenIndex + token.length;
            continue;
          }

          // Special handling for compound colors (like $codes and #codes)
          if (color.startsWith("COMPOUND:")) {
            const parts = color.split(":");
            const prefixColor = parts[1]; // Color for prefix symbol ($ or #)
            const identifierColor = parts[2]; // Color for identifier part

            // Get the actual prefix character from the token
            const prefixChar = token.charAt(0); // Could be $ or #
            
            // Apply prefix color to the symbol
            result += `\\${prefixColor}\\${prefixChar}`;
            // Apply identifier color to rest of token
            result += `\\${identifierColor}\\${token.substring(1)}`;
            lastColor = identifierColor; // Set last color to the identifier color
          }
          // Special handling for rainbow coloring
          else if (color === "RAINBOW" && token === "rainbow") {
            // ROYGBIV rainbow colors for each character
            const rainbowColors = ["red", "orange", "yellow", "lime", "blue", "purple", "magenta"];
            for (let charIndex = 0; charIndex < token.length; charIndex++) {
              const charColor = rainbowColors[charIndex % rainbowColors.length];
              result += `\\${charColor}\\${token[charIndex]}`;
            }
            lastColor = null; // Reset so next token gets proper color
          }
          // Special handling for zebra coloring
          else if (color === "ZEBRA" && token === "zebra") {
            // Alternating black/white colors for each character
            const zebraColors = ["black", "white"];
            for (let charIndex = 0; charIndex < token.length; charIndex++) {
              const charColor = zebraColors[charIndex % zebraColors.length];
              result += `\\${charColor}\\${token[charIndex]}`;
            }
            lastColor = null; // Reset so next token gets proper color
          }
          // Special handling for fade expressions like "fade:red-blue-yellow"
          else if (token.startsWith("fade:") && color === "mediumseagreen") {
            // Parse the fade expression and color each part
            const fadeResult = this.colorFadeExpression(token);
            result += fadeResult;
            lastColor = null; // Reset so next token gets proper color
          } else {
            // Add color escape sequence when color changes
            if (color !== lastColor) {
              result += `\\${color}\\`;
              lastColor = color;
            }
            // Add the token itself normally
            result += token;
          }

          // Update our position in the source
          sourceIndex = tokenIndex + token.length;
        }
      }

      // Add any remaining whitespace at the end
      if (sourceIndex < this.syntaxHighlightSource.length) {
        result += this.syntaxHighlightSource.substring(sourceIndex);
      }

      return result;
    } catch (error) {
      console.warn("Error building colored kidlisp string:", error);
      // Fallback to plain white text
      return `\\white\\${this.syntaxHighlightSource}`;
    }
  }

  // Check if a token is part of a timing expression and get its state
  // One pass over a token list for the highlighter: the paren depth before
  // each token, and where the timing tokens (1s... 2s 3f!) sit. Each token
  // used to rescan everything before it, every frame, so a long piece (the
  // daily crawl, 36 KB) spent seconds per frame colouring its own label.
  tokenScan(tokens) {
    let scan = (this.tokenScans ||= new WeakMap()).get(tokens);
    if (scan) return scan;
    const depth = new Array(tokens.length + 1), timing = [];
    let d = 0;
    for (let i = 0; i < tokens.length; i++) {
      depth[i] = d;
      const t = tokens[i];
      if (t === "(") d++;
      else if (t === ")") d--;
      else if (/^\d*\.?\d+[sf](?:\.\.\.?|!)?$/.test(t)) timing.push(i);
    }
    depth[tokens.length] = d;
    scan = { depth, timing };
    this.tokenScans.set(tokens, scan);
    return scan;
  }

  getTimingTokenState(token, tokens, index) {
    // First, check if the current token itself is a timing token
    if (/^\d*\.?\d+[sf]\.\.\.?$/.test(token)) {
      // Cycle timers - sequential execution
      // Try to find this timing key in our active tracking
      // We need to check all possible timing keys since we don't know the exact arg count here
      for (const [timingKey, data] of this.activeTimingExpressions) {
        if (timingKey.startsWith(token + "_")) {
          return {
            timingKey,
            currentIndex: data.currentIndex,
            totalArgs: data.totalArgs,
            isBlinking: this.isTimingBlinking(token),
            isInActiveArg: true // The timing token itself is always "active"
          };
        }
      }

      // Fallback to sequence counters if not in active expressions
      for (const [timingKey, currentIndex] of this.sequenceCounters) {
        if (timingKey.startsWith(token + "_")) {
          const argCount = parseInt(timingKey.split("_")[1]) || 0;
          return {
            timingKey,
            currentIndex,
            totalArgs: argCount,
            isBlinking: this.isTimingBlinking(token),
            isInActiveArg: true
          };
        }
      }
    } else if (/^\d*\.?\d+[sf]!?$/.test(token)) {
      // Delay timers - all contents blink when triggered
      return {
        timingKey: token,
        currentIndex: 0,
        totalArgs: 1,
        isBlinking: this.isTimingBlinking(token),
        isActive: this.isDelayTimerActive(token), // Track active display period
        isInActiveArg: true,
        isDelayTimer: true // Mark as delay timer for special handling
      };
    }

    // Check if this token is inside a timing expression's arguments
    for (const i of this.tokenScan(tokens).timing) {
      if (i >= index) break;
      const prevToken = tokens[i];

      // Handle cycle timer arguments
      if (/^\d*\.?\d+[sf]\.\.\.?$/.test(prevToken)) {
        // Try to find this timing key in our active tracking
        for (const [timingKey, data] of this.activeTimingExpressions) {
          if (timingKey.startsWith(prevToken + "_")) {
            // Check if current token is within one of the timing arguments
            const argInfo = this.getTokenArgPosition(tokens, i, index);

            if (argInfo && argInfo.argIndex < data.totalArgs) {
              const isActive = argInfo.argIndex === data.currentIndex;
              return {
                timingKey,
                currentIndex: data.currentIndex,
                totalArgs: data.totalArgs,
                isBlinking: this.isTimingBlinking(prevToken),
                isInActiveArg: isActive
              };
            }
          }
        }

        // Fallback to sequence counters
        for (const [timingKey, currentIndex] of this.sequenceCounters) {
          if (timingKey.startsWith(prevToken + "_")) {
            const argCount = parseInt(timingKey.split("_")[1]) || 0;
            const argInfo = this.getTokenArgPosition(tokens, i, index);
            if (argInfo && argInfo.argIndex < argCount) {
              return {
                timingKey,
                currentIndex,
                totalArgs: argCount,
                isBlinking: this.isTimingBlinking(prevToken),
                isInActiveArg: argInfo.argIndex === currentIndex
              };
            }
          }
        }
      } else if (/^\d*\.?\d+[sf]!?$/.test(prevToken)) {
        // Handle delay timer arguments - always return state to control visibility
        const isBlinking = this.isTimingBlinking(prevToken);
        const isActive = this.isDelayTimerActive(prevToken);

        const argInfo = this.getTokenArgPosition(tokens, i, index);
        if (argInfo !== null) {
          return {
            timingKey: prevToken,
            currentIndex: 0,
            totalArgs: 1,
            isBlinking: isBlinking,
            isActive: isActive,
            isInActiveArg: true, // For delay timers, all arguments are controlled by timer state
            isDelayTimer: true
          };
        }
      }
    }

    return null; // Not part of any timing expression
  }

  // Get which argument position a token is in relative to a timing token
  getTokenArgPosition(tokens, timingIndex, tokenIndex) {
    let argIndex = -1; // Start at -1, will increment to 0 for first argument
    let parenDepth = 0;
    let currentTokenPos = timingIndex + 1;

    while (currentTokenPos < tokens.length && currentTokenPos <= tokenIndex) {
      const token = tokens[currentTokenPos];

      if (token === "(") {
        parenDepth++;
        if (parenDepth === 1) {
          // Start of a new s-expression argument
          argIndex++;
        }
      } else if (token === ")") {
        parenDepth--;
        if (parenDepth < 0) {
          // We've exited the timing expression
          break;
        }
      } else if (parenDepth === 0) {
        // Atom at depth 0 is a new argument (like "box" in "3s... box line circle")
        argIndex++;
      }

      if (currentTokenPos === tokenIndex) {
        return { argIndex, tokenDepth: parenDepth };
      }

      currentTokenPos++;
    }

    return null; // Token not found in timing arguments
  }

  // Get the arguments count for a timing expression (for key generation)
  getTimingArgsCount(tokens, timingIndex) {
    let argCount = 0;
    let parenDepth = 0;
    let currentTokenPos = timingIndex + 1;

    while (currentTokenPos < tokens.length) {
      const token = tokens[currentTokenPos];

      if (token === "(") {
        parenDepth++;
        if (parenDepth === 1) {
          // This is the start of a new s-expression argument
          argCount++;
        }
      } else if (token === ")") {
        parenDepth--;
        if (parenDepth < 0) {
          // We've exited the timing expression
          break;
        }
      } else if (parenDepth === 0 && token !== timingIndex) {
        // This is an atom at depth 0 (like "box" in "3s... box line circle")
        argCount++;
      }
      
      currentTokenPos++;
    }

    return argCount;
  }

  // Get the arguments for a timing expression
  getTimingArgs(tokens, timingIndex) {
    const args = [];
    let parenDepth = 0;
    let currentArg = [];
    let foundArgs = false;

    for (let i = timingIndex + 1; i < tokens.length; i++) {
      const token = tokens[i];

      if (token === "(") {
        parenDepth++;
        currentArg.push(token);
        if (!foundArgs) {
          foundArgs = true;
        }
      } else if (token === ")") {
        parenDepth--;
        currentArg.push(token);

        if (parenDepth === 0) {
          if (foundArgs && currentArg.length > 0) {
            args.push(currentArg);
            currentArg = [];
          }
          if (foundArgs) break; // End of timing arguments
        }
      } else if (parenDepth === 0 && foundArgs) {
        // We're at the same level as the timing token, end of arguments
        break;
      } else if (parenDepth > 0) {
        currentArg.push(token);
      }
    }

    return args;
  }

  // Check if a token is inside an active timing expression argument
  getTimingExpressionState(token, tokens, index) {
    // Debug: log active timing expressions periodically
    // if ((token === "box" || token === "line") && this.frameCount % 60 === 0) {
    //   console.log(`🕐 DEBUG: Active timing expressions:`, Array.from(this.activeTimingExpressions.entries()));
    // }

    // Check if we're inside any active timing expression
    for (const [timingKey, timingData] of this.activeTimingExpressions) {
      // For each active timing expression, check if this token is part of it
      const tokenPosition = this.findTokenInTimingArgs(token, index, tokens, timingData);

      if (tokenPosition.found) {
        const isInActiveArg = tokenPosition.argIndex === timingData.currentIndex;

        // Debug: Log timing state for tokens we care about (only when frame count is divisible by 30 to reduce spam)
        if ((token === "line" || token === "box" || token === "(" || token === ")") && this.frameCount % 30 === 0) {
          // console.log(`🕐 Token "${token}" timing state: argIndex=${tokenPosition.argIndex}, currentIndex=${timingData.currentIndex}, isInActiveArg=${isInActiveArg}`);
        }

        return {
          isInActiveArg: isInActiveArg,
          currentArgIndex: tokenPosition.argIndex,
          currentIndex: timingData.currentIndex,
          timingKey,
          timingData
        };
      }
    }

    return null; // Not in any timing expression
  }

  findTokenInTimingArgs(token, tokenIndex, tokens, timingData) {
    // Instead of manually parsing tokens, let's use the fact that we already have
    // the parsed AST structure. Find the timing expression in the AST and check
    // which argument contains our token.

    // Debug: log what we're looking for (commented out - too frequent)
    // if (token === "box") {
    //   console.log(`🔍🔍 findTokenInTimingArgs for "${token}" at index ${tokenIndex}`);
    //   console.log(`🔍🔍 Looking for timingData.timingToken:`, timingData.timingToken);
    //   console.log(`🔍🔍 Available tokens:`, tokens);
    // }

    // Find the timing expression AST node that corresponds to this timing token
    const timingExpressions = this.findTimingExpressionsInAST(this.ast, timingData.timingToken);

    // if (token === "box") {
    //   console.log(`🔍🔍 Found timing expressions in AST:`, timingExpressions);
    // }

    // For each timing expression, check if our token is part of its arguments
    for (const timingExpr of timingExpressions) {
      // First check if the token is directly inside an argument
      const argIndex = this.findTokenInTimingExpressionArgs(token, tokenIndex, tokens, timingExpr);
      if (argIndex !== -1) {
        // if (token === "box") {
        //   console.log(`🔍🔍 TOKEN FOUND in arg ${argIndex}!`);
        // }
        return { found: true, argIndex };
      }

      // For parentheses, we need to check if they bound a timing argument s-expression
      if (token === "(" || token === ")") {
        const parenArgIndex = this.findParenthesesInTimingArgs(tokenIndex, tokens, timingExpr);
        if (parenArgIndex !== -1) {
          return { found: true, argIndex: parenArgIndex };
        }
      }
    }

    return { found: false };
  }

  // Find timing expressions in the AST that match the given timing token
  findTimingExpressionsInAST(ast, timingToken) {
    const results = [];

    if (Array.isArray(ast)) {
      // Check if this array is a timing expression
      if (ast.length > 1 && ast[0] === timingToken) {
        results.push(ast);
      }

      // Recursively search sub-expressions
      for (const item of ast) {
        results.push(...this.findTimingExpressionsInAST(item, timingToken));
      }
    }

    return results;
  }

  // Find which timing argument a parenthesis belongs to by analyzing token positions
  findParenthesesInTimingArgs(parenIndex, tokens, timingExpr) {
    // Find the position range of the timing expression in the token stream
    const timingToken = timingExpr[0]; // e.g., "2s..."
    const timingStartIndex = tokens.indexOf(timingToken);

    if (timingStartIndex === -1) return -1;

    // Find the matching closing parenthesis for the timing expression
    let parenCount = 0;
    let timingEndIndex = -1;
    for (let i = timingStartIndex - 1; i < tokens.length; i++) { // Start before timing token to catch opening paren
      if (tokens[i] === "(") {
        parenCount++;
        if (parenCount === 1 && i < timingStartIndex) {
          // This is the opening paren of the timing expression
          continue;
        }
      } else if (tokens[i] === ")") {
        parenCount--;
        if (parenCount === 0) {
          timingEndIndex = i;
          break;
        }
      }
    }

    if (timingEndIndex === -1) return -1;

    // Check if our parenthesis is within the timing expression range
    if (parenIndex <= timingStartIndex || parenIndex >= timingEndIndex) {
      return -1; // Parenthesis is outside the timing expression
    }

    // Now we need to figure out which argument this parenthesis belongs to
    // by analyzing the structure between timingStartIndex and timingEndIndex
    const args = timingExpr.slice(1); // Skip the timing token
    let currentArgIndex = 0;
    let currentTokenPos = timingStartIndex + 1; // Start after timing token

    for (let argIndex = 0; argIndex < args.length; argIndex++) {
      const arg = args[argIndex];

      // Calculate how many tokens this argument should consume
      const argTokenCount = this.countTokensInExpression(arg);
      const argEndPos = currentTokenPos + argTokenCount - 1;

      // Check if our parenthesis falls within this argument's range
      if (parenIndex >= currentTokenPos && parenIndex <= argEndPos) {
        return argIndex;
      }

      currentTokenPos = argEndPos + 1;
    }

    return -1; // Parenthesis not found in any argument
  }

  // Count how many tokens an AST expression would consume in the token stream
  countTokensInExpression(expr) {
    if (typeof expr === "string" || typeof expr === "number") {
      return 1;
    }
    if (Array.isArray(expr)) {
      // Array expressions have opening paren + contents + closing paren
      let count = 2; // ( and )
      for (const item of expr) {
        count += this.countTokensInExpression(item);
      }
      return count;
    }
    return 1;
  }

  // Find which argument of a timing expression contains a specific token
  findTokenInTimingExpressionArgs(token, tokenIndex, tokens, timingExpr) {
    // timingExpr is like ["2s...", [["line"], ["line"]], ["box", 0, 0, 25, 25]]
    // We need to find which argument (index 1, 2, etc.) contains our token

    // Debug: log the structure for tokens we care about
    // if ((token === "line" || token === "box") && this.frameCount % 60 === 0) {
    // console.log(`🔍 findTokenInTimingExpressionArgs for "${token}":`, JSON.stringify(timingExpr, null, 2));
    // }

    const args = timingExpr.slice(1); // Skip the timing token itself

    for (let argIndex = 0; argIndex < args.length; argIndex++) {
      if (this.doesExpressionContainToken(args[argIndex], token)) {
        if ((token === "line" || token === "box") && this.frameCount % 60 === 0) {
          // console.log(`🔍 Token "${token}" found in arg ${argIndex}:`, JSON.stringify(args[argIndex], null, 2));
        }
        return argIndex;
      }
    }

    return -1; // Token not found in any argument
  }

  // Check if an AST expression contains a specific token
  doesExpressionContainToken(expr, token) {
    if (typeof expr === "string") {
      return expr === token;
    }
    if (typeof expr === "number") {
      // Handle numeric tokens - convert both to string for comparison
      return expr.toString() === token;
    }
    if (Array.isArray(expr)) {
      return expr.some(item => this.doesExpressionContainToken(item, token));
    }
    return false;
  }

  // Determine the color for a specific token based on its type and context
  getTokenColor(token, tokens, index) {
    // 🚨 SYNTAX ERROR HIGHLIGHTING: Check if there are validation errors
    if (this.lastValidationErrors && this.lastValidationErrors.length > 0) {
      // Highlight problematic syntax in red
      const errors = this.lastValidationErrors.join(' ');
      
      // Check for missing closing parentheses - highlight unclosed opening parens
      if (errors.includes('closing parenthes')) {
        if (token === '(') {
          // Count how many closing parens exist after this opening paren
          let depth = 1; // Start at 1 because we're currently at an opening paren
          let isClosed = false;
          
          for (let i = index + 1; i < tokens.length; i++) {
            if (tokens[i] === '(') {
              depth++;
            } else if (tokens[i] === ')') {
              depth--;
              if (depth === 0) {
                // This opening paren has a matching closing paren
                isClosed = true;
                break;
              }
            }
          }
          
          // If this paren is never closed, highlight it in red
          if (!isClosed) {
            console.log(`🔴 Highlighting unclosed paren at token index ${index}`);
            return "red";
          }
        }
      }
      
      // Check for too many closing parens
      if (errors.includes('Too many closing')) {
        if (token === ')') {
          // Count balance to find extra closing parens
          let balance = 0;
          for (let i = 0; i <= index; i++) {
            if (tokens[i] === '(') balance++;
            if (tokens[i] === ')') balance--;
            if (balance < 0 && i === index) return "red"; // Extra closing paren
          }
        }
      }
      
      // Check for unmatched quotes
      if (errors.includes('Unmatched') && errors.includes('quote')) {
        if (token.startsWith('"') || token.startsWith("'")) {
          // This is a string token - check if quotes are balanced up to this point
          const quoteChar = token[0];
          let quoteCount = 0;
          
          // Count quotes in all tokens up to and including this one
          for (let i = 0; i <= index; i++) {
            const t = tokens[i];
            if (t.startsWith(quoteChar)) {
              quoteCount++;
            }
          }
          
          // If odd number of quotes, this is likely the unmatched one
          if (quoteCount % 2 !== 0) {
            // Check if there are any more quotes after this
            let hasMatchingQuote = false;
            for (let i = index + 1; i < tokens.length; i++) {
              if (tokens[i].startsWith(quoteChar)) {
                hasMatchingQuote = true;
                break;
              }
            }
            if (!hasMatchingQuote) return "red"; // Unmatched quote - highlight in red
          }
        }
      }
    }

    // First check if this token is affected by timing expressions
    const timingExprState = this.getTimingExpressionState(token, tokens, index);

    // Check for cycle timing patterns (3s..., 5f..., etc.)
    if (/^\d*\.?\d+[sf]\.\.\.?$/.test(token)) {
      const timingState = this.getTimingTokenState(token, tokens, index);
      
      // In edit mode, simulate blinking based on time or frames
      if (this.isEditMode) {
        const blinkState = this.getTimingEditBlinkState(token);
        if (blinkState.isBlinking) {
          return "lime"; // Brief lime flash
        }
        return "yellow"; // Yellow rest of the time
      }
      
      // In display mode, use actual execution state
      if (timingState && timingState.isBlinking) {
        return "red"; // Bright red flash when timing first triggers
      }

      // Check if cycle timer is in its brief lime flash period (similar to delay timers)
      if (this.isTimingBlinking(token)) {
        return "lime"; // Brief lime flash when cycle timer triggers
      }

      // Check if this timing token has an active expression running
      if (timingState && (timingState.currentIndex !== undefined)) {
        return "yellow"; // Show yellow when timing expression is actively running (matches delay timers)
      }
      return "yellow"; // Yellow for inactive timing tokens like "1s...", "2s..."
    }

    // Check for delay timing patterns (1.25s, 0.5s, 3f, 5f, etc.)
    if (/^\d*\.?\d+[sf]!?$/.test(token)) {
      const timingState = this.getTimingTokenState(token, tokens, index);
      
      // In edit mode, simulate blinking based on time or frames  
      if (this.isEditMode) {
        const blinkState = this.getTimingEditBlinkState(token);
        if (blinkState.isBlinking) {
          return "red"; // Brief red flash
        }
        return "yellow"; // Yellow rest of the time
      }
      
      // In display mode, use actual execution state
      if (timingState && timingState.isBlinking) {
        return "red"; // Bright red flash when delay timer triggers
      }
      if (timingState && timingState.isActive) {
        return "cyan"; // Show cyan when delay timer is in active display period
      }
      // Note: The timer token itself (like "1s") is always visible
      // The transparency only applies to the contents inside the timer expression
      return "yellow"; // Yellow for inactive delay timing tokens like "1s", "0.5s"
    }

    // If this token is inside a timing expression, color it based on active state
    if (timingExprState) {
      // Exclude parentheses from timing-based color changes to prevent flashing
      if (token === "(" || token === ")") {
        // Parentheses should use normal syntax highlighting, not timing colors
        const normalColor = this.getNormalTokenColor(token, tokens, index);
        return normalColor || "192,192,192"; // Default to gray
      }
      
      // In edit mode, simulate the cycle timer behavior
      if (this.isEditMode) {
        const timingToken = timingExprState.timingData.timingToken;
        const now = performance.now();
        const totalArgs = timingExprState.timingData.totalArgs;
        const tokenArgIndex = timingExprState.currentArgIndex;
        const cyclePosition = this.getTimingCyclePosition(timingToken, totalArgs, now);
        const isInBlinkPhase = this.getTimingEditBlinkState(timingToken, now).isBlinking;

        // If this is the active argument
        if (tokenArgIndex === cyclePosition) {
          // Active argument: blink lime at cycle start, otherwise show normal colors
          if (isInBlinkPhase) {
            return "lime"; // Lime flash for active argument
          }
          // Fall through to normal coloring for active argument when not blinking
        } else {
          // Inactive argument: desaturate to grayscale for clear contrast while keeping readability
          const normalColor = this.getNormalTokenColor(token, tokens, index);
          if (normalColor) {
            const rgb = this.parseColorToRGB(normalColor);
            if (rgb) {
              const desaturated = this.desaturateColor(rgb);
              if (desaturated) {
                return desaturated.join(',');
              }
            }
          }
          return "128,128,128"; // Fallback to medium gray
        }
      } else {
        // In display mode, use actual execution state
        if (timingExprState.isInActiveArg) {
          // Check if the timing token for this expression is currently blinking
          const isTimingBlinking = this.isTimingBlinking(timingExprState.timingData.timingToken);
          if (isTimingBlinking) {
            // Flash bright lime when cycle timer first triggers (brief flash)
            return "lime";
          }
          // After the brief lime flash, allow normal syntax highlighting to show through
          // by falling through to normal coloring logic below (similar to delay timers)
        } else {
          // This token is in an inactive timing argument - show transparent in display mode
          return "255,255,255,0"; // White with 0 alpha (transparent) for display
        }
      }
    }

    // Check if this token is inside a cycle timer (even in edit mode where timingExprState is null)
    // This handles edit mode where we don't have actual execution state
    if (this.isEditMode && !timingExprState) {
      // Look backwards for a cycle timer token
      for (let i = index - 1; i >= 0; i--) {
        const prevToken = tokens[i];
        
        // Found a cycle timer token
        if (/^\d*\.?\d+[sf]\.\.\.?$/.test(prevToken)) {
          // Check if current token is within this cycle timer's arguments
          const argInfo = this.getTokenArgPosition(tokens, i, index);
          if (argInfo !== null && argInfo.argIndex >= 0) {
            // This token is inside a cycle timer!
            const now = performance.now();

            // Calculate total args for this cycle timer
            const totalArgs = this.getTimingArgsCount(tokens, i);

            if (totalArgs === 0) {
              break; // No arguments, not in a timing expression
            }

            const cyclePosition = this.getTimingCyclePosition(prevToken, totalArgs, now);
            const isInBlinkPhase = this.getTimingEditBlinkState(prevToken, now).isBlinking;

            // Exclude parentheses from timing colors
            if (token === "(" || token === ")") {
              const normalColor = this.getNormalTokenColor(token, tokens, index);
              return normalColor || "192,192,192";
            }

            // If this is the active argument (held for full duration)
            if (argInfo.argIndex === cyclePosition) {
              // Active argument: show lime flash at cycle start, then normal colors
              if (isInBlinkPhase) {
                return "lime"; // Brief lime flash at start of hold period
              }
              // Otherwise fall through to show normal syntax highlighting (argument is held/visible)
            } else {
              // Inactive argument: desaturate to grayscale for clear contrast while keeping readability
              const normalColor = this.getNormalTokenColor(token, tokens, index);
              if (normalColor) {
                const rgb = this.parseColorToRGB(normalColor);
                if (rgb) {
                  const desaturated = this.desaturateColor(rgb);
                  if (desaturated) {
                    return desaturated.join(',');
                  }
                }
              }
              return "128,128,128"; // Fallback to medium gray
            }
            break; // Found the timer, stop searching
          }
        }
        
        // Stop searching if we hit an opening paren that would enclose the timing expression
        if (prevToken === '(' && i < index - 1) {
          // Check if the next token after this paren is a cycle timer
          if (i + 1 < tokens.length && !/^\d*\.?\d+[sf]\.\.\.?$/.test(tokens[i + 1])) {
            break;
          }
        }
      }
    }

    // Check if this token is inside a (? ...) or (choose ...) expression in edit mode
    // Show the "active" choice with full color, desaturate others (similar to timing expressions)
    if (this.isEditMode && token !== "(" && token !== ")") {
      for (let i = index - 1; i >= 0; i--) {
        const prevToken = tokens[i];

        // Found a ? or choose function call
        if ((prevToken === "?" || prevToken === "choose") && i > 0 && tokens[i - 1] === "(") {
          const argInfo = this.getTokenArgPosition(tokens, i, index);
          if (argInfo !== null && argInfo.argIndex >= 0) {
            const totalArgs = this.getTimingArgsCount(tokens, i);
            if (totalArgs > 1) {
              // Cycle through choices at ~1.5s per choice
              // Offset by expression position so multiple ? expressions cycle out of phase
              const now = performance.now();
              const holdDuration = 1500;
              const offset = (i * 577) % holdDuration; // Spread phases using prime multiplier
              const cyclePosition = Math.floor((now + offset) / holdDuration) % totalArgs;
              const blinkDuration = 150;
              const cyclePhase = (now + offset) % holdDuration;
              const isInBlinkPhase = cyclePhase < blinkDuration;

              if (argInfo.argIndex === cyclePosition) {
                // Active choice: brief lime flash at transition, then normal colors
                if (isInBlinkPhase) {
                  return "lime";
                }
                // Fall through to normal coloring
              } else {
                // Inactive choice: desaturate
                const normalColor = this.getNormalTokenColor(token, tokens, index);
                if (normalColor) {
                  const rgb = this.parseColorToRGB(normalColor);
                  if (rgb) {
                    const desaturated = this.desaturateColor(rgb);
                    if (desaturated) {
                      return desaturated.join(',');
                    }
                  }
                }
                return "128,128,128";
              }
            }
          }
          break;
        }

        // Stop searching at enclosing paren that isn't for ? or choose
        if (prevToken === '(') {
          break;
        }
      }
    }

    // Check if this token is inside a delay timer
    const delayTimerState = this.getTimingTokenState(token, tokens, index);

    if (delayTimerState && delayTimerState.isDelayTimer) {
      // Exclude parentheses from delay timer color changes to prevent flashing
      if (token === "(" || token === ")") {
        // Parentheses should use normal syntax highlighting, not timing colors
        const normalColor = this.getNormalTokenColor(token, tokens, index);
        return normalColor || "192,192,192"; // Default to gray
      }
      
      // In edit mode, simulate delay timer blinking
      if (this.isEditMode) {
        const timingToken = delayTimerState.timingKey;
        const now = performance.now();
        if (this.getTimingEditBlinkState(timingToken, now).isBlinking) {
          return "red"; // Red flash for delay timer contents
        }
        
        // When not blinking, show desaturated syntax highlighting
        const normalColor = this.getNormalTokenColor(token, tokens, index);
        if (normalColor) {
          // Desaturate to grayscale while preserving brightness for readability
          const rgb = this.parseColorToRGB(normalColor);
          if (rgb) {
            const desaturated = this.desaturateColor(rgb);
            if (desaturated) {
              return desaturated.join(',');
            }
          }
        }
        return "128,128,128"; // Fallback to medium gray
      }
      
      // In display mode (running code), use actual timer state
      if (delayTimerState.isBlinking) {
        // All contents of delay timer flash red when triggered (brief flash)
        return "red"; // Red flash to match the timer number flash
      }
      if (delayTimerState.isActive) {
        // During active period, allow normal syntax highlighting to show through
        // by falling through to normal coloring logic below
      } else {
        // When inactive, show as transparent (greyed out, only shadows visible)
        return "255,255,255,0"; // White with 0 alpha (transparent) for display
      }
    }

    // For all other tokens, use normal coloring
    const normalColor = this.getNormalTokenColor(token, tokens, index);

    // Safety check: ensure we always return a valid color
    if (!normalColor) {
      console.warn(`⚠️ getNormalTokenColor returned undefined for token:`, token);
      return "orange"; // Fallback color
    }

    return normalColor;
  }

  // Parse color name to RGB array [r, g, b]
  parseColorToRGB(colorName) {
    // Handle RGB format like "255,128,64"
    if (colorName.includes(',')) {
      const parts = colorName.split(',').map(v => parseInt(v.trim()));
      if (parts.length >= 3 && parts.every(v => !isNaN(v))) {
        return parts.slice(0, 3);
      }
    }
    
    // Named color mapping (common KidLisp colors)
    const colorMap = {
      'white': [255, 255, 255],
      'black': [0, 0, 0],
      'red': [255, 0, 0],
      'green': [0, 255, 0],
      'blue': [0, 0, 255],
      'yellow': [255, 255, 0],
      'cyan': [0, 255, 255],
      'magenta': [255, 0, 255],
      'orange': [255, 165, 0],
      'purple': [128, 0, 128],
      'lime': [0, 255, 0],
      'pink': [255, 192, 203],
      'gray': [128, 128, 128],
      'darkgray': [64, 64, 64],
      'lightgray': [192, 192, 192],
      'darkred': [139, 0, 0],
      'darkgreen': [0, 100, 0],
      'darkblue': [0, 0, 139],
    };
    
    return colorMap[colorName.toLowerCase()] || null;
  }

  // Desaturate a color (convert to grayscale while preserving brightness)
  desaturateColor(rgb, amount = 0.75) {
    if (!rgb || rgb.length < 3) return null;
    // Use luminance formula to calculate grayscale value
    const gray = Math.floor(0.299 * rgb[0] + 0.587 * rgb[1] + 0.114 * rgb[2]);
    // Blend between original color and grayscale based on amount
    // amount = 1.0 means fully desaturated (grayscale)
    // amount = 0.0 means no desaturation (original color)
    const r = Math.floor(rgb[0] * (1 - amount) + gray * amount);
    const g = Math.floor(rgb[1] * (1 - amount) + gray * amount);
    const b = Math.floor(rgb[2] * (1 - amount) + gray * amount);
    return [r, g, b];
  }

  // Get the normal color for a token (the original getTokenColor logic)
  getNormalTokenColor(token, tokens, index) {
    // Check for comments first
    if (token.startsWith(";")) {
      return "gray";
    }

    // Check for strings (quoted text)
    if (token.startsWith('"') && token.endsWith('"')) {
      return "yellow";
    }

    // Check for $codes (embedded layer references) - handle loading states
    if (token.startsWith("$") && token.length > 1 && /^[$][0-9A-Za-z]+$/.test(token)) {
      const cacheId = token.substring(1); // Remove $ prefix

      if (this.loadingEmbeddedLayers.has(cacheId)) {
        // Show red blinking for loading $codes - return compound color
        const now = performance.now();
        const blinkInterval = 200; // Blink every 200ms
        const isBlinking = Math.floor(now / blinkInterval) % 2 === 0;
        const mainColor = isBlinking ? "red" : "darkred";
        return `COMPOUND:${mainColor}:${mainColor}`; // Both parts same color when loading
      } else if (this.loadedEmbeddedLayers.has(cacheId)) {
        // Show VHS retro 3-frame blinking $ with bright lime identifier for loaded $codes
        const now = performance.now();
        const magicBlinkInterval = 150; // Fast 3-frame blink every 150ms
        const frame = Math.floor(now / magicBlinkInterval) % 3;
        const dollarColor = frame === 0 ? "yellow" : frame === 1 ? "hotpink" : "limegreen";
        return `COMPOUND:${dollarColor}:lime`; // $ cycles through retro VHS colors, identifier is lime
      } else {
        // Default brighter $ with lime identifier for unprocessed $codes
        return "COMPOUND:limegreen:lime"; // $ is bright lime green, identifier is lime
      }
    }

    // Check for #codes (painting references) - colorful highlighting
    if (token.startsWith("#") && token.length > 1 && /^[#][0-9A-Za-z]{1,8}$/.test(token)) {
      // Static colorful # symbol with solid code color
      return `COMPOUND:magenta:orange`; // # is magenta, code is orange
    }

    // Check for !codes (tape references) - VHS-style colorful highlighting
    if (token.startsWith("!") && token.length > 1 && /^[!][0-9A-Za-z]+$/.test(token)) {
      const tapeCode = token.substring(1); // Remove ! prefix
      const tapeEmbed = this.tapeEmbeds?.get(tapeCode);
      
      if (tapeEmbed?.isLoading) {
        // Show red blinking for loading tapes
        const now = performance.now();
        const blinkInterval = 200;
        const isBlinking = Math.floor(now / blinkInterval) % 2 === 0;
        const mainColor = isBlinking ? "red" : "darkred";
        return `COMPOUND:${mainColor}:${mainColor}`;
      } else if (tapeEmbed?.frames?.length > 0) {
        // Loaded tape - VHS retro 3-frame blinking like $codes
        const now = performance.now();
        const magicBlinkInterval = 150;
        const frame = Math.floor(now / magicBlinkInterval) % 3;
        const bangColor = frame === 0 ? "cyan" : frame === 1 ? "magenta" : "yellow";
        return `COMPOUND:${bangColor}:cyan`; // ! cycles VHS colors, code is cyan
      } else if (tapeEmbed?.loadError) {
        // Error state - red
        return `COMPOUND:red:darkred`;
      } else {
        // Default state - cyan/teal for tape codes
        return `COMPOUND:cyan:teal`;
      }
    }

    // Check for RGB channel highlighting (e.g., "255 0 0" should show R in red, G in green, B in blue)
    // This must come BEFORE general number coloring to override pink
    if (/^-?\d+(\.\d+)?$/.test(token)) {
      // Check if this number is part of a 3-number RGB sequence
      const prevToken = index > 0 ? tokens[index - 1] : null;
      const nextToken = index < tokens.length - 1 ? tokens[index + 1] : null;
      const next2Token = index < tokens.length - 2 ? tokens[index + 2] : null;
      
      const isNumeric = (t) => t && /^-?\d+(\.\d+)?$/.test(t);
      
      // Check if we're in a 3-number sequence (current is R, G, or B channel)
      if (isNumeric(nextToken) && isNumeric(next2Token)) {
        // This is the R (red) channel - first of three numbers
        // Scale red intensity by the actual value (0-255)
        const value = Math.max(0, Math.min(255, parseFloat(token)));
        return `${value},0,0`; // Red channel with scaled intensity
      } else if (isNumeric(prevToken) && isNumeric(nextToken)) {
        // This is the G (green) channel - middle of three numbers
        // Scale green intensity by the actual value (0-255)
        const value = Math.max(0, Math.min(255, parseFloat(token)));
        return `0,${value},0`; // Green channel with scaled intensity
      } else if (isNumeric(prevToken)) {
        const prev2Token = index > 1 ? tokens[index - 2] : null;
        if (isNumeric(prev2Token)) {
          // This is the B (blue) channel - last of three numbers
          // Scale blue intensity by the actual value (0-255)
          // Use the deepskyblue ratio: 0,191,255 = 0%, 75%, 100%
          const value = Math.max(0, Math.min(255, parseFloat(token)));
          const greenComponent = Math.round(value * 0.75); // 75% of blue value
          return `0,${greenComponent},${value}`; // Blue channel with deepskyblue hue
        }
      }
      
      // Not part of RGB sequence, use default pink for numbers
      return "pink";
    }

    // Check for timing patterns (but exclude pure numbers which were handled above)
    if (/^\d*\.?\d+[sf]!?$/.test(token)) {
      // Check if this timing token is currently blinking
      if (this.isTimingBlinking(token)) {
        return "red"; // Bright red flash when timing triggers
      }
      return "yellow"; // Yellow for timing like "1s", "0.5s", "3f"
    }

    // Check for parentheses - use rainbow nesting colors
    if (token === "(" || token === ")") {
      return this.getParenthesesColor(tokens, index);
    }

    // Check for commas - use the same rainbow colors as parentheses for visual consistency
    if (token === ",") {
      return this.getParenthesesColor(tokens, index);
    }

    // Check for special color markers FIRST (before function check)
    // Special case for "rainbow" - return special marker for rainbow coloring
    if (token === "rainbow") {
      return "RAINBOW";
    }

    // Special case for "zebra" - return special marker for zebra coloring
    if (token === "zebra") {
      return "ZEBRA";
    }

    // Check if this is a color code like "c0", "c1", etc.
    if (token.match(/^c\d+$/)) {
      const colorIndex = parseInt(token.substring(1));
      if (staticColorMap[colorIndex]) {
        const colorValue = staticColorMap[colorIndex];
        if (Array.isArray(colorValue) && colorValue.length >= 3) {
          const rgbColor = `${colorValue[0]},${colorValue[1]},${colorValue[2]}`;
          return rgbColor;
        }
      }
    }

    // Check if this is a pattern code like "p0", "p1", etc.
    if (token.match(/^p\d+$/)) {
      const patternIndex = parseInt(token.substring(1));
      // p0 = rainbow, p1 = zebra
      if (patternIndex === 0) {
        return "RAINBOW";
      } else if (patternIndex === 1) {
        return "ZEBRA";
      }
    }

    // Check if this is a valid CSS color name
    if (cssColors && cssColors[token]) {
      // Return the actual color value for CSS colors like "red", "blue", etc.
      const colorValue = cssColors[token];
      if (Array.isArray(colorValue) && colorValue.length >= 3) {
        const rgbColor = `${colorValue[0]},${colorValue[1]},${colorValue[2]}`;
        // Return as RGB format for the HUD system
        return rgbColor;
      }
    }

    // Check if this token is a function name (first token after opening paren)
    if (index > 0 && tokens[index - 1] === "(") {
      return this.getFunctionColor(token);
    }

    // Check if this is a fade expression like "fade:red-blue-yellow"
    if (token.startsWith("fade:")) {
      // For now, return a special fade color - we'll handle the multi-color highlighting separately
      return "mediumseagreen"; // Give fade expressions a distinct emerald color
    }

    // Check if this is a bare function call (likely at start of line or after newline)
    // This handles KidLisp's auto-wrapping of non-parenthetical expressions
    if (this.isBareFunction(token, tokens, index)) {
      return this.getFunctionColor(token);
    }

    // Check if this is a known function name (even if not directly after parentheses)
    const knownFunctions = [
      "wipe", "ink", "line", "box", "flood", "circle", "write", "paste", "stamp", "point", "poly", "embed",
      "print", "debug", "random", "sin", "cos", "tan", "floor", "ceil", "round",
      "noise", "choose", "?", "...", "..", "overtone", "mic", "amplitude",
      "melody", "speaker", "resolution", "lines", "wiggle", "shape", "scroll",
      "flip", "spin", "resetSpin", "smoothspin", "sort", "zoom", "blur", "contrast", "pan", "unpan",
      "mask", "unmask", "steal", "putback", "label", "len", "now", "die",
      "tap", "draw", "not", "range", "mul", "log", "no", "yes", "fade", "jump"
    ];

    // Special case for "fade" function - give it a distinct color
    if (token === "fade") {
      return "mediumseagreen"; // Use emerald/medium sea green for the fade function
    }

    // Math operators get special green color
    if (["+", "-", "*", "/", "%", "mod", "=", ">", "<", ">=", "<=", "abs", "sqrt", "min", "max"].includes(token)) {
      return "lime";
    }

    if (knownFunctions.includes(token)) {
      return "cyan"; // Changed from blue to cyan (teal)
    }

    // Default for variables and other identifiers
    return "orange";
  }

  // Helper method to determine if a token is a bare function call
  isBareFunction(token, tokens, index) {
    // Don't treat tokens that are clearly arguments as bare functions
    if (index > 0) {
      const prevToken = tokens[index - 1];
      // If previous token is an opening paren, this is already handled as a function
      if (prevToken === "(") {
        return false;
      }
      // If previous token is not a closing paren or start of expression, this is likely an argument
      if (prevToken !== ")") {
        return false;
      }
    }

    // Check if this looks like a function name
    if (!/^[a-zA-Z_]\w*$/.test(token)) {
      return false;
    }

    // Check against known functions and CSS colors
    const knownFunctions = [
      "wipe", "ink", "line", "box", "flood", "circle", "write", "paste", "stamp", "point", "poly", "embed",
      "print", "debug", "random", "sin", "cos", "tan", "floor", "ceil", "round",
      "noise", "choose", "?", "...", "..", "overtone", "rainbow", "mic", "amplitude",
      "melody", "speaker", "resolution", "lines", "wiggle", "shape", "scroll",
      "flip", "spin", "resetSpin", "smoothspin", "sort", "zoom", "blur", "contrast", "pan", "unpan",
      "mask", "unmask", "steal", "putback", "label", "len", "now", "die",
      "tap", "draw", "not", "range", "mul", "log", "no", "yes", "bake", "jump"
    ];

    return knownFunctions.includes(token) || (cssColors && cssColors[token]);
  }

  // Helper method to get the appropriate color for a function
  getFunctionColor(token) {
    // Check for $codes first (they can be used as function calls)
    if (token.startsWith("$") && token.length > 1 && /^[$][0-9A-Za-z]+$/.test(token)) {
      const cacheId = token.substring(1); // Remove $ prefix

      if (this.loadingEmbeddedLayers.has(cacheId)) {
        // Show red blinking for loading $codes
        const now = performance.now();
        const blinkInterval = 200; // Blink every 200ms
        const isBlinking = Math.floor(now / blinkInterval) % 2 === 0;
        const mainColor = isBlinking ? "red" : "darkred";
        return `COMPOUND:${mainColor}:${mainColor}`; // Both parts same color when loading
      } else if (this.loadedEmbeddedLayers.has(cacheId)) {
        // Show green $ with bright cyan identifier for loaded $codes
        return "COMPOUND:lime:cyan"; // $ is lime green, identifier is cyan
      } else {
        // Default green $ with teal identifier for unprocessed $codes
        return "COMPOUND:green:teal"; // $ is green, identifier is teal
      }
    }

    // Check for !codes (tape references)
    if (token.startsWith("!") && token.length > 1 && /^[!][0-9A-Za-z]+$/.test(token)) {
      const tapeCode = token.substring(1);
      const tapeEmbed = this.tapeEmbeds?.get(tapeCode);
      
      if (tapeEmbed?.isLoading) {
        const now = performance.now();
        const blinkInterval = 200;
        const isBlinking = Math.floor(now / blinkInterval) % 2 === 0;
        const mainColor = isBlinking ? "red" : "darkred";
        return `COMPOUND:${mainColor}:${mainColor}`;
      } else if (tapeEmbed?.frames?.length > 0) {
        return "COMPOUND:cyan:teal"; // Loaded tape
      } else if (tapeEmbed?.loadError) {
        return `COMPOUND:red:darkred`;
      } else {
        return `COMPOUND:cyan:teal`; // Default tape color
      }
    }

    // Math operators get special green color
    if (["+", "-", "*", "/", "%", "mod", "=", ">", "<", ">=", "<=", "abs", "sqrt", "min", "max"].includes(token)) {
      return "lime";
    }

    // Special forms and control flow
    if (["def", "if", "cond", "later", "once", "lambda", "let", "do"].includes(token)) {
      return "purple";
    }

    // Repeat gets its own lighter color for better readability
    if (token === "repeat") {
      return "magenta"; // Lighter than purple, more readable
    }

    // All other functions should be teal instead of blue
    return "cyan";
  }

  // Get color for parentheses based on nesting depth (rainbow pattern)
  getParenthesesColor(tokens, index) {
    // Nesting depth at this position.
    let depth = this.tokenScan(tokens).depth[index];

    // Adjust depth for closing parentheses
    if (tokens[index] === ")") {
      depth--;
    }

    // Ensure depth is not negative
    depth = Math.max(0, depth);

    // Rainbow colors for different nesting depths
    const parenColors = [
      "192,192,192", // Light gray (depth 0)
      "255,215,0",   // Gold (depth 1) 
      "255,165,0",   // Orange (depth 2)
      "255,105,180", // Hot pink (depth 3)
      "138,43,226",  // Blue violet (depth 4)
      "0,191,255",   // Deep sky blue (depth 5)
      "50,205,50"    // Lime green (depth 6)
    ];

    // Cycle through colors for deeper nesting
    const colorIndex = depth % parenColors.length;
    const color = parenColors[colorIndex];

    // Safety check
    if (!color) {
      console.warn(`⚠️ getParenthesesColor returning undefined. depth=${depth}, colorIndex=${colorIndex}, token=${tokens[index]}`);
      return "192,192,192"; // Fallback to light gray
    }

    return color;
  }

  // Check if an expression matches the currently executing one
  isExpressionMatch(posText, executingExpr) {
    if (typeof executingExpr === "string") {
      return posText.includes(executingExpr);
    } else if (Array.isArray(executingExpr)) {
      const exprStr = JSON.stringify(executingExpr);
      return posText.includes(executingExpr[0]); // Match function name
    }
    return false;
  }

  // Determine the type of expression for syntax coloring
  getExpressionType(exprText) {
    const trimmed = exprText.trim();

    if (trimmed.startsWith("(")) {
      // Extract function name
      const match = trimmed.match(/^\(\s*([^\s)]+)/);
      if (match) {
        const funcName = match[1];

        // Special forms and control flow
        if (
          ["def", "if", "cond", "repeat", "later", "once", "lambda", "let", "do"].includes(funcName)
        ) {
          return "special";
        }

        // Drawing and graphics functions
        if (
          ["ink", "wipe", "line", "box", "circle", "write", "paste", "stamp", "point", "poly", "embed"].includes(
            funcName,
          )
        ) {
          return "function";
        }

        // Math and comparison functions
        if (["+", "-", "*", "/", "=", ">", "<", ">=", "<=", "mod", "abs", "sqrt"].includes(funcName)) {
          return "function";
        }

        // Other built-in functions
        if (["print", "debug", "random", "sin", "cos", "tan", "floor", "ceil", "round"].includes(funcName)) {
          return "function";
        }

        return "function";
      }
    } else if (/^-?\d+(\.\d+)?$/.test(trimmed)) {
      return "number";
    } else if (trimmed.startsWith('"') && trimmed.endsWith('"')) {
      return "string";
    } else if (trimmed.startsWith(";")) {
      return "comment";
    } else {
      return "variable";
    }

    return "unknown";
  }

  // Update HUD with syntax highlighted kidlisp
  async updateHUDWithSyntaxHighlighting(api) {
    // console.log("🔥 updateHUDWithSyntaxHighlighting called!", {
    //   hasHud: !!api.hud,
    //   hasLabel: !!api.hud?.label,
    //   hasSyntaxHighlightSource: !!this.syntaxHighlightSource
    // });
    if (!api.hud || !api.hud.label || !this.syntaxHighlightSource) return;
    // A pack hides its label (disk.mjs hideLabel), so don't colour it.
    if (typeof window !== "undefined" && window.acPACK_MODE && !window.acKEEP_LABEL) return;
    // A hidden label is not coloured either: colouring the source tokens
    // every paint was a fifth of a big piece's frame (worker profile of the
    // compiled Fía piece, 2026-10-11) with nolabel set. When the label shows,
    // ten times a second is enough for its blinking timers.
    if (api.hud.hidden?.()) return;
    // `?nosource` (sketches, the prompt's 'code shortcut): keep the plain
    // piece-name label, e.g. `$gni`, instead of the source.
    if (api.hud.sourceless?.()) return;
    const nowMs = typeof performance !== "undefined" ? performance.now() : Date.now();
    if (this.hudColoredAt && nowMs - this.hudColoredAt < 100 && this.hudColoredSource === this.syntaxHighlightSource) return;
    this.hudColoredAt = nowMs; this.hudColoredSource = this.syntaxHighlightSource;

    const coloredString = this.buildColoredKidlispString();
    if (coloredString) {
      // Check if we have cached KidLisp owner info for attribution
      let attributionText = "";
      if (api.cachedKidlispOwner) {
        // Use cached handle if we already fetched it for this sub
        if (this.cachedOwnerSub === api.cachedKidlispOwner && this.cachedOwnerHandle) {
          attributionText = ` \\gray\\by @${this.cachedOwnerHandle}`;
        } else {
          // Fetch handle for new sub (async, will show on next frame)
          this.getHandleFromSub(api.cachedKidlispOwner);
        }
      }

      // Only enable syntax highlighting for inline kidlisp pieces from source,
      // not for .lisp files which should show plain piece names
      if (!this.isLispFile) {
        // Set HUD to support inline colors AND disable piece name color override
        api.hud.supportsInlineColor = true;
        api.hud.disablePieceNameColoring = true; // Disable automatic piece name coloring

        // Always force cache invalidation for syntax highlighting by updating frame hash
        // This ensures that color changes in KidLisp syntax highlighting are detected
        api.hud.frameHash = performance.now();

        // Call HUD label with colored string plus attribution if available
        api.hud.label(coloredString + attributionText, undefined, 0);
      } else {
        // For .lisp files, use default HUD behavior without syntax highlighting
        // This will show the plain piece name with normal coloring
        api.hud.supportsInlineColor = false;
        api.hud.disablePieceNameColoring = false;

        // Don't call hud.label() for .lisp files - let the normal HUD system handle it
      }
    }
  }

  // Fetch handle from user sub using the /handle API endpoint (with caching)
  async getHandleFromSub(userSub) {
    // Don't re-fetch if we already have this handle cached
    if (this.cachedOwnerSub === userSub && this.cachedOwnerHandle) {
      return this.cachedOwnerHandle;
    }

    try {
      const response = await fetch(`/handle?for=${userSub}`);
      if (response.status === 200) {
        const data = await response.json();
        this.cachedOwnerHandle = data.handle;
        this.cachedOwnerSub = userSub;
        return data.handle;
      }
    } catch (error) {
      console.warn("Error fetching handle:", error);
    }

    // Clear cache if fetch failed
    this.cachedOwnerHandle = null;
    this.cachedOwnerSub = null;
    return null;
  }

  // Helper method to strip color codes (copied from clock.mjs pattern)
  stripColorCodes(str) {
    return str.replace(/\\[a-zA-Z0-9]+\\/g, "");
  }

  // Resize a pixel buffer while preserving overlapping content
  resizePixelBufferPreserve(bufferObj, targetWidth, targetHeight, fillAlpha = 0) {
    const width = Math.max(0, Math.floor(targetWidth || 0));
    const height = Math.max(0, Math.floor(targetHeight || 0));
    const pixelCount = width * height * 4;

    const newPixels = new Uint8ClampedArray(Math.max(0, pixelCount));

    if (fillAlpha !== 0 && pixelCount > 0) {
      for (let i = 3; i < pixelCount; i += 4) {
        newPixels[i] = fillAlpha;
      }
    }

    if (bufferObj?.pixels && bufferObj.width && bufferObj.height) {
      const oldPixels = bufferObj.pixels;
      const copyWidth = Math.min(bufferObj.width, width);
      const copyHeight = Math.min(bufferObj.height, height);

      if (copyWidth > 0 && copyHeight > 0) {
        for (let y = 0; y < copyHeight; y++) {
          const oldRowStart = (y * bufferObj.width) * 4;
          const newRowStart = (y * width) * 4;
          newPixels.set(
            oldPixels.subarray(oldRowStart, oldRowStart + copyWidth * 4),
            newRowStart,
          );
        }
      }
    }

    return {
      width,
      height,
      pixels: newPixels,
    };
  }

  ensureBakedLayerSize(bakedLayer, targetWidth, targetHeight) {
    if (!bakedLayer || !bakedLayer.buffer) return;

    if (
      bakedLayer.width === targetWidth &&
      bakedLayer.height === targetHeight &&
      bakedLayer.buffer.width === targetWidth &&
      bakedLayer.buffer.height === targetHeight
    ) {
      return;
    }

    const resized = this.resizePixelBufferPreserve(
      bakedLayer.buffer,
      targetWidth,
      targetHeight,
      0,
    );

    bakedLayer.buffer = resized;
    bakedLayer.width = resized.width;
    bakedLayer.height = resized.height;
  }

  runWithBakedBuffer(api, callback) {
    if (!this.bakedLayers || this.bakedLayers.length === 0) {
      return false;
    }

    const bakedLayer = this.bakedLayers[0];
    if (!bakedLayer?.buffer) {
      return false;
    }

    if (api.screen?.width && api.screen?.height) {
      this.ensureBakedLayerSize(bakedLayer, api.screen.width, api.screen.height);
    }

    const originalScreen = api.screen;
    api.page(bakedLayer.buffer);
    try {
      callback(bakedLayer);
    } finally {
      api.page(originalScreen);
    }

    return true;
  }

  beginBakedFrameRouting(api) {
    if (!this.hasBakedContent || !this.bakedLayers || this.bakedLayers.length === 0) {
      this.frameRoutingContext = null;
      return () => {};
    }

    const bakedLayer = this.bakedLayers[0];
    if (!bakedLayer?.buffer) {
      this.frameRoutingContext = null;
      return () => {};
    }

    if (api.screen?.width && api.screen?.height) {
      this.ensureBakedLayerSize(bakedLayer, api.screen.width, api.screen.height);
    }

    const originalScreen = api.screen;
    this.frameRoutingContext = {
      originalScreen,
      bakedLayer,
      currentTarget: "baked"
    };

    if (VERBOSE) {
      const sampleIdx = 0;
      const sample = Array.from(bakedLayer.buffer.pixels.slice(sampleIdx, sampleIdx + 4));
      console.log(`🍞 beginBakedFrameRouting: Routing to baked layer, first pixel before routing:`, sample);
    }

    api.page(bakedLayer.buffer);

    if (VERBOSE) {
      const sampleIdx = 0;
      const sample = Array.from(api.screen.pixels.slice(sampleIdx, sampleIdx + 4));
      console.log(`🍞 beginBakedFrameRouting: After routing, api.screen first pixel:`, sample);
    }

    return () => {
      this.endBakedFrameRouting(api);
    };
  }

  switchToPostBakeRouting(api) {
    if (!this.postBakeLayer) {
      return false;
    }

    // Resize overlay if needed
    if (
      api.screen?.width &&
      api.screen?.height &&
      (this.postBakeLayer.width !== api.screen.width || this.postBakeLayer.height !== api.screen.height)
    ) {
      this.postBakeLayer = this.resizePixelBufferPreserve(
        this.postBakeLayer,
        api.screen.width,
        api.screen.height,
        0,
      );
    }

    // Save the original screen buffer on first switch
    if (!this.frameRoutingContext) {
      this.frameRoutingContext = {
        originalScreen: api.screen,
        currentTarget: "postBake"
      };
    }

    // Switch api.screen to point to the overlay buffer
    api.page(this.postBakeLayer);
    this.frameRoutingContext.currentTarget = "postBake";
    
    console.log("🍞 Switched to post-bake overlay buffer - api.screen now points to overlay");
    console.log("🍞 api.screen.width:", api.screen?.width, "overlay.width:", this.postBakeLayer.width);
    console.log("🍞 postBakeLayer.pixels identity:", this.postBakeLayer.pixels.slice(0, 4));
    console.log("🍞 api.screen has pixels?", !!api.screen.pixels);
    
    if (VERBOSE) console.log("🍞 Switched to post-bake overlay buffer");
    
    return true;
  }

  endBakedFrameRouting(api) {
    if (!this.frameRoutingContext) {
      return;
    }

    if (VERBOSE) {
      const sampleIdx = 0;
      const sample = Array.from(api.screen.pixels.slice(sampleIdx, sampleIdx + 4));
      console.log(`🍞 endBakedFrameRouting: Before restoring, api.screen first pixel:`, sample);
    }

    const { originalScreen, bakedLayer } = this.frameRoutingContext;
    
    if (VERBOSE && bakedLayer?.buffer?.pixels) {
      const sampleIdx = 0;
      const sample = Array.from(bakedLayer.buffer.pixels.slice(sampleIdx, sampleIdx + 4));
      console.log(`🍞 endBakedFrameRouting: Baked layer first pixel:`, sample);
    }
    
    if (originalScreen) {
      api.page(originalScreen);
    }

    if (VERBOSE) {
      const sampleIdx = 0;
      const sample = Array.from(api.screen.pixels.slice(sampleIdx, sampleIdx + 4));
      console.log(`🍞 endBakedFrameRouting: After restoring, api.screen first pixel:`, sample);
    }

    this.frameRoutingContext = null;
  }

  executePreBakeDraw(api, drawFn) {
    if (!this.suppressDrawingBeforeBake) {
      drawFn();
      return true;
    }

    if (this.frameRoutingContext?.currentTarget === "baked") {
      drawFn();
      return true;
    }

    return this.runWithBakedBuffer(api, () => {
      drawFn();
    });
  }

  // Render baked layers - execute pre-bake code and composite the result
  renderBakedLayers(api) {
    if (!this.bakedLayers || this.bakedLayers.length === 0) {
      if (VERBOSE && this.hasBakedContent) {
        console.log("🍞 renderBakedLayers: No baked layers to render despite hasBakedContent=true");
      }
      return;
    }

    const screenWidth = api.screen?.width;
    const screenHeight = api.screen?.height;

    // Process each baked layer
    this.bakedLayers.forEach((bakedLayer, index) => {
      if (!bakedLayer || !bakedLayer.buffer) {
        if (VERBOSE) console.log(`🍞 renderBakedLayers: Layer ${index} has no buffer`);
        return;
      }

      if (VERBOSE) {
        const sampleIdx = 0;
        const sample = bakedLayer.buffer.pixels?.slice(sampleIdx, sampleIdx + 4);
        console.log(`🍞 renderBakedLayers: Layer ${index} first pixel:`, sample);
      }

      if (screenWidth && screenHeight) {
        this.ensureBakedLayerSize(bakedLayer, screenWidth, screenHeight);
      }

      if (bakedLayer.buffer.width !== bakedLayer.width || bakedLayer.buffer.height !== bakedLayer.height) {
        console.warn(`🍞 Buffer size mismatch on layer ${index}: buffer=${bakedLayer.buffer.width}x${bakedLayer.buffer.height} metadata=${bakedLayer.width}x${bakedLayer.height}`);
      }

      // Baked buffer already updated during AST evaluation; just composite it now

      // Composite the updated baked layer onto the main screen
      this.compositeBakedLayer(api, bakedLayer.buffer);
    });
  }

  // Manual pixel compositing for baked layers
  compositeBakedLayer(api, bakedLayer) {
    if (!api.screen?.pixels || !bakedLayer.pixels) {
      return;
    }

    const currentPixels = api.screen.pixels;
    const bakedPixels = bakedLayer.pixels;
    const currentWidth = api.screen.width;
    const currentHeight = api.screen.height;
    const bakedWidth = bakedLayer.width;
    const bakedHeight = bakedLayer.height;

    // Handle different buffer sizes by compositing the overlapping area
    const width = Math.min(currentWidth, bakedWidth);
    const height = Math.min(currentHeight, bakedHeight);

    // Composite baked pixels underneath current content with proper alpha blending
    for (let y = 0; y < height; y++) {
      for (let x = 0; x < width; x++) {
        const currentIndex = (y * currentWidth + x) * 4;
        const bakedIndex = (y * bakedWidth + x) * 4;

        // Get current pixel (foreground)
        const currentR = currentPixels[currentIndex];
        const currentG = currentPixels[currentIndex + 1];
        const currentB = currentPixels[currentIndex + 2];
        const currentA = currentPixels[currentIndex + 3] / 255;

        // Get baked pixel (background)
        const bakedR = bakedPixels[bakedIndex];
        const bakedG = bakedPixels[bakedIndex + 1];
        const bakedB = bakedPixels[bakedIndex + 2];
        const bakedA = bakedPixels[bakedIndex + 3] / 255;

        // Alpha compositing: current over baked
        // Formula: result = foreground * alpha_f + background * (1 - alpha_f)
        // But we need to account for both alphas properly
        const outA = currentA + bakedA * (1 - currentA);
        
        if (outA > 0) {
          const outR = (currentR * currentA + bakedR * bakedA * (1 - currentA)) / outA;
          const outG = (currentG * currentA + bakedG * bakedA * (1 - currentA)) / outA;
          const outB = (currentB * currentA + bakedB * bakedA * (1 - currentA)) / outA;
          
          currentPixels[currentIndex] = Math.round(outR);
          currentPixels[currentIndex + 1] = Math.round(outG);
          currentPixels[currentIndex + 2] = Math.round(outB);
          currentPixels[currentIndex + 3] = Math.round(outA * 255);
        }
      }
    }
  }

  // Composite the post-bake overlay on top of the baked background
  compositePostBakeLayer(api, overlayLayer) {
    if (!api.screen?.pixels || !overlayLayer.pixels) {
      console.log("🍞 compositePostBakeLayer: Missing buffers!");
      return;
    }

    // Debug: Check if overlay has any non-transparent pixels
    let nonTransparentCount = 0;
    for (let i = 3; i < overlayLayer.pixels.length; i += 4) {
      if (overlayLayer.pixels[i] > 0) nonTransparentCount++;
    }
    console.log(`🍞 compositePostBakeLayer: Overlay has ${nonTransparentCount} non-transparent pixels`);

    const currentPixels = api.screen.pixels;
    const overlayPixels = overlayLayer.pixels;
    const currentWidth = api.screen.width;
    const currentHeight = api.screen.height;
    const overlayWidth = overlayLayer.width;
    const overlayHeight = overlayLayer.height;

    // Handle different buffer sizes by compositing the overlapping area
    const width = Math.min(currentWidth, overlayWidth);
    const height = Math.min(currentHeight, overlayHeight);

    // Composite overlay pixels on top of current content
    for (let y = 0; y < height; y++) {
      for (let x = 0; x < width; x++) {
        const currentIndex = (y * currentWidth + x) * 4;
        const overlayIndex = (y * overlayWidth + x) * 4;

        // Get overlay pixel (foreground)
        const overlayR = overlayPixels[overlayIndex];
        const overlayG = overlayPixels[overlayIndex + 1];
        const overlayB = overlayPixels[overlayIndex + 2];
        const overlayA = overlayPixels[overlayIndex + 3] / 255;

        // Skip fully transparent overlay pixels
        if (overlayA === 0) continue;

        // Get current pixel (background - from baked layer)
        const currentR = currentPixels[currentIndex];
        const currentG = currentPixels[currentIndex + 1];
        const currentB = currentPixels[currentIndex + 2];
        const currentA = currentPixels[currentIndex + 3] / 255;

        // Alpha compositing: overlay over current
        const outA = overlayA + currentA * (1 - overlayA);
        
        if (outA > 0) {
          const outR = (overlayR * overlayA + currentR * currentA * (1 - overlayA)) / outA;
          const outG = (overlayG * overlayA + currentG * currentA * (1 - overlayA)) / outA;
          const outB = (overlayB * overlayA + currentB * currentA * (1 - overlayA)) / outA;
          
          currentPixels[currentIndex] = Math.round(outR);
          currentPixels[currentIndex + 1] = Math.round(outG);
          currentPixels[currentIndex + 2] = Math.round(outB);
          currentPixels[currentIndex + 3] = Math.round(outA * 255);
        }
      }
    }
  }

  // Helper method to create embedded layer from source code
  createEmbeddedLayerFromSource(source, cacheId, layerKey, width, height, x, y, alpha, api) {
    // console.log(`🛠️ createEmbeddedLayerFromSource called for ${layerKey}`);
    // Check if there's already an existing layer for this key
    const existingLayer = this.embeddedLayerCache.get(layerKey);
    if (existingLayer) {
      // Updating existing layer - log removed for performance

      // Check if source code has changed
      if (existingLayer.source !== source) {
        // Source changed, clearing buffer - log removed for performance

        // Clear the buffer when source changes
        if (existingLayer.buffer && existingLayer.buffer.pixels) {
          // Fast buffer clear using fill
          existingLayer.buffer.pixels.fill(0);
          // Buffer cleared - log removed for performance
        }
        // Buffer was just wiped — re-bake the first-line color on next render.
        existingLayer.firstLineColorApplied = false;
      }

      // 🔄 REUSE existing KidLisp instance but reset execution state
      const embeddedKidLisp = existingLayer.kidlispInstance;

      // 🚨 CRITICAL: Clear onceExecuted to allow re-execution of once blocks
      // This was causing scroll commands to not execute on second load
      embeddedKidLisp.onceExecuted.clear();

      // CRITICAL: Restore isolated timing state for existing layers
      const layerCacheKey = `${layerKey}_timing`;
      let existingTimingState = this.embeddedLayerCache?.get?.(layerCacheKey);
      
      if (existingTimingState) {
        // Restore persistent timing state for this specific layer
        embeddedKidLisp.frameCount = existingTimingState.frameCount || 0;
        embeddedKidLisp.frameCounter = existingTimingState.frameCounter || 0;
        embeddedKidLisp.lastSecondExecutions = existingTimingState.lastSecondExecutions || {};
        embeddedKidLisp.sequenceCounters = new Map(existingTimingState.sequenceCounters || []);
        embeddedKidLisp.timingStates = new Map(existingTimingState.timingStates || []);
        // Restore the random state too for consistency
        if (existingTimingState.randomState) {
          embeddedKidLisp.randomState = existingTimingState.randomState;
        }
      } else {
        // Fresh reset - start with clean isolated timing state
        embeddedKidLisp.frameCount = 0;
        embeddedKidLisp.frameCounter = 0;
        embeddedKidLisp.lastSecondExecutions = {};
        embeddedKidLisp.sequenceCounters = new Map();
        embeddedKidLisp.timingStates = new Map();
        // Give a unique random seed for existing layers that don't have cached state
        if (!embeddedKidLisp.randomSeed) {
          embeddedKidLisp.randomSeed = embeddedKidLisp.execution ? embeddedKidLisp.execution.seed : Date.now() + Math.random() + (source.hashCode?.() || 0);
          embeddedKidLisp.randomState = embeddedKidLisp.randomSeed;
        }
      }
      embeddedKidLisp.localEnv = { ...this.localEnv };

      // Ensure it remains marked as a nested instance
      embeddedKidLisp.isNestedInstance = true;

      // Update the alpha value
      existingLayer.alpha = alpha;
      // Reset local frame count for fresh timing on reload
      existingLayer.localFrameCount = 0;

      return existingLayer;
    }

    // Create new embedded layer
    const embeddedKidLisp = new KidLisp({ execution: this.execution?.fork(layerKey) });
    embeddedKidLisp.inclusionPath = [...this.inclusionPath, cacheId];
    
    // Track which embedded code this instance is running (for console error attribution)
    embeddedKidLisp.embeddedSourceId = cacheId;
    
    // CRITICAL: Give each embedded layer a unique random seed for isolated random state
    embeddedKidLisp.randomSeed = embeddedKidLisp.execution ? embeddedKidLisp.execution.seed : Date.now() + Math.random() + (source.hashCode?.() || 0);
    embeddedKidLisp.randomState = embeddedKidLisp.randomSeed;
    
    // CRITICAL: Each embedded layer needs ISOLATED but PERSISTENT timing state
    // Check if we have cached timing state for this layer
    const layerCacheKey = `${layerKey}_timing`;
    let existingTimingState = this.embeddedLayerCache?.get?.(layerCacheKey);
    
    if (existingTimingState) {
      // Restore persistent timing state for this specific layer
      embeddedKidLisp.frameCount = existingTimingState.frameCount || 0;
      embeddedKidLisp.frameCounter = existingTimingState.frameCounter || 0;
      embeddedKidLisp.lastSecondExecutions = existingTimingState.lastSecondExecutions || {};
      embeddedKidLisp.sequenceCounters = new Map(existingTimingState.sequenceCounters || []);
      embeddedKidLisp.timingStates = new Map(existingTimingState.timingStates || []);
      // Restore the random state too for consistency
      if (existingTimingState.randomState) {
        embeddedKidLisp.randomState = existingTimingState.randomState;
      }
    } else {
      // Fresh layer - start with clean timing state
      embeddedKidLisp.frameCount = 0;
      embeddedKidLisp.frameCounter = 0;
      embeddedKidLisp.lastSecondExecutions = {};
      embeddedKidLisp.sequenceCounters = new Map();
      embeddedKidLisp.timingStates = new Map();
    }
    embeddedKidLisp.localEnv = { ...this.localEnv };

    // Mark this as a nested instance to enable immediate mode for commands like blur/scroll
    embeddedKidLisp.isNestedInstance = true;

    // IMPORTANT: Share the source cache with embedded instances
    // This allows nested embeds to use already-cached KidLisp source code
    embeddedKidLisp.embeddedSourceCache = this.embeddedSourceCache;
    // Mutable layers and timelines stay instance-local. Sharing this cache
    // let one child's viewport eviction remove its parent's or sibling's layers.

    // Preprocess source to fix scroll syntax
    let processedSource = source;

    // Convert bare scroll expressions to proper function calls
    // Pattern 1: "scroll 0.1" -> "(scroll 0.1)"
    processedSource = processedSource.replace(/^scroll\s+([\d.]+)$/gm, '(scroll $1)');

    // Pattern 2: "scroll 0 (? 1 -1)" -> "(scroll 0 (? 1 -1))"
    processedSource = processedSource.replace(/^scroll\s+(.+)$/gm, '(scroll $1)');

    const parsedCode = embeddedKidLisp.parse(processedSource);

    // Apply the same precompilation as the main instance
    const precompiledCode = embeddedKidLisp.precompileAST(parsedCode);

    // Set the AST for the embedded instance so detectFirstLineColor can work
    embeddedKidLisp.ast = JSON.parse(JSON.stringify(precompiledCode));
    // Embedded AST debug log removed for performance

    // Detect and store first-line color for embedded layer (like fade strings)
    embeddedKidLisp.detectFirstLineColor();
    // New embedded layer firstLineColor debug log removed for performance
    // Source code debug log removed for performance

    // Check if we already have a buffer for this layer (for persistence)
    let embeddedBuffer;

    // Ensure embeddedLayers is initialized
    if (!this.embeddedLayers) {
      console.log("🚨 embeddedLayers was null, reinitializing to empty array");
      this.embeddedLayers = [];
    }

    const persistentLayer = this.embeddedLayers.find(layer => layer.cacheId === layerKey);
    if (persistentLayer && persistentLayer.buffer) {
      // Check if the source code has changed
      if (persistentLayer.source === source) {
        // Reusing existing buffer - log removed for performance
        embeddedBuffer = persistentLayer.buffer;
      } else {
        // Source changed, clearing buffer - logs removed for performance

        // Source changed, clear the buffer and create a new one
        if (persistentLayer.buffer && persistentLayer.buffer.pixels) {
          // Initialize with transparent black for proper alpha accumulation
          for (let i = 0; i < persistentLayer.buffer.pixels.length; i += 4) {
            persistentLayer.buffer.pixels[i] = 0;     // R
            persistentLayer.buffer.pixels[i + 1] = 0; // G
            persistentLayer.buffer.pixels[i + 2] = 0; // B
            persistentLayer.buffer.pixels[i + 3] = 0; // A - transparent!
          }
          console.log(`🎨 EMBEDDED BUFFER CLEAR: Reinitialized buffer with transparent black [0,0,0,0]`);
        }
        embeddedBuffer = persistentLayer.buffer; // Reuse cleared buffer

        // Update the layer's source code
        persistentLayer.source = source;
        persistentLayer.parsedCode = precompiledCode;
        persistentLayer.kidlispInstance = embeddedKidLisp;
        // Buffer was just wiped — re-bake the first-line color on next render.
        persistentLayer.firstLineColorApplied = false;
      }
    } else {
      // � REFRAME OPTIMIZATION: Check if we can reuse existing buffer during size changes
      let foundCompatibleBuffer = false;
      if (existingLayer && existingLayer.buffer) {
        const currentSize = existingLayer.buffer.width * existingLayer.buffer.height;
        const newSize = width * height;

        // If the new size is smaller or equal, reuse the existing buffer
        // This prevents buffer recreation during reframe operations
        if (newSize <= currentSize && existingLayer.buffer.width >= width && existingLayer.buffer.height >= height) {
          embeddedBuffer = existingLayer.buffer;
          foundCompatibleBuffer = true;
          console.log(`🔄 Reusing existing buffer during reframe: ${width}x${height} fits in ${existingLayer.buffer.width}x${existingLayer.buffer.height}`);

          // Initialize used area with opaque black
          if (embeddedBuffer.pixels) {
            const totalPixels = width * height;
            for (let i = 0; i < totalPixels; i++) {
              const pixelIndex = i * 4;
              embeddedBuffer.pixels[pixelIndex] = 0;     // R
              embeddedBuffer.pixels[pixelIndex + 1] = 0; // G
              embeddedBuffer.pixels[pixelIndex + 2] = 0; // B
              embeddedBuffer.pixels[pixelIndex + 3] = 255; // A - opaque!
            }
            console.log(`🎨 EMBEDDED BUFFER REFRAME: Initialized used area with opaque black [0,0,0,255]`);
          }
        }
      }

      // �🔄 BUFFER POOLING: Try to get a buffer from the pool first
      if (!foundCompatibleBuffer) {
        const bufferSizeKey = `${width}x${height}`;
        const pooledBuffers = this.bufferPool.get(bufferSizeKey);

        if (pooledBuffers && pooledBuffers.length > 0) {
          embeddedBuffer = pooledBuffers.pop();
          // console.log(`🔄 Reused pooled buffer ${bufferSizeKey} (${pooledBuffers.length} remaining)`);

          // Initialize the reused buffer with transparent black for proper alpha accumulation
          if (embeddedBuffer.pixels) {
            for (let i = 0; i < embeddedBuffer.pixels.length; i += 4) {
              embeddedBuffer.pixels[i] = 0;     // R
              embeddedBuffer.pixels[i + 1] = 0; // G
              embeddedBuffer.pixels[i + 2] = 0; // B
              embeddedBuffer.pixels[i + 3] = 0; // A - transparent!
            }
            console.log(`🎨 EMBEDDED BUFFER INIT: Initialized buffer with transparent black [0,0,0,0]`);
          }
        } else {
          // Use optimized buffer creation
          embeddedBuffer = this.createOrReuseBuffer(width, height);
        }
      }
    }

    if (!embeddedBuffer) {
      console.error("❌ Failed to create embedded buffer for:", layerKey);
      return undefined;
    }

    // 🎨 Initialize buffer with firstLineColor (mirrors how standalone mode seeds layer0).
    // This gives scroll/accumulation effects visible content to work with on frame 1.
    // Only done ONCE at creation — subsequent frames accumulate on top naturally.
    if (embeddedKidLisp.firstLineColor && embeddedBuffer.pixels) {
      const flc = embeddedKidLisp.firstLineColor;
      let bgRgb = null;
      if (typeof flc === 'string' && flc.startsWith('fade:')) {
        const fadeColors = embeddedKidLisp.parseFadeString(flc);
        if (fadeColors && fadeColors.length > 0) bgRgb = fadeColors[0];
      } else {
        const resolved = embeddedKidLisp.resolveColorToRGBA(flc, {});
        if (resolved && resolved[3] > 0) bgRgb = resolved;
      }
      if (bgRgb) {
        const px = embeddedBuffer.pixels;
        const r = bgRgb[0], g = bgRgb[1], b = bgRgb[2];
        for (let i = 0, len = px.length; i < len; i += 4) {
          px[i] = r; px[i + 1] = g; px[i + 2] = b; px[i + 3] = 255;
        }
      }
    }

    const embeddedLayer = {
      id: `embedded_${Date.now()}_${Math.random().toString(36).substr(2, 9)}`, // Unique ID for each layer
      cacheId: layerKey,
      originalCacheId: cacheId,
      width,
      height,
      x,
      y,
      alpha, // Store alpha value for blending
      buffer: embeddedBuffer,
      kidlispInstance: embeddedKidLisp,
      parsedCode: precompiledCode,
      source,
      sourceCode: source, // Store for timing pattern extraction
      timingPattern: this.extractTimingPattern(source), // Pre-extract timing pattern
      localFrameCount: 0,  // Start with fresh frame count for proper timing
      // Store timing context information if this layer was created within a timing expression
      timingContext: this.currentTimingContext ? {
        timingKey: this.currentTimingContext.timingKey,
        argumentIndex: this.currentTimingContext.currentIndex,
        cacheId: cacheId // Store the specific cache ID this layer corresponds to
      } : null
    };

    // Ensure embeddedLayers is initialized before pushing
    if (!this.embeddedLayers) {
      console.log("🚨 embeddedLayers was null during push, reinitializing to empty array");
      this.embeddedLayers = [];
    }

    // 🎯 FIX: Check if a layer with this cacheId already exists (shouldn't happen but safeguard against duplication)
    const existingIndex = this.embeddedLayers.findIndex(l => l.cacheId === layerKey);
    if (existingIndex !== -1) {
      // Replace the existing layer instead of pushing a new one
      console.log(`⚠️ Replacing existing embedded layer at index ${existingIndex}: ${layerKey}`);
      const oldLayer = this.embeddedLayers[existingIndex];
      if (oldLayer.buffer) {
        this.returnBufferToPool(oldLayer.buffer, oldLayer.width, oldLayer.height);
      }
      this.embeddedLayers[existingIndex] = embeddedLayer;
    } else {
      this.embeddedLayers.push(embeddedLayer);

      // Auto-enable adaptive density when first embedded layer is created.
      // Embedded layers are the main perf bottleneck — auto-scale to maintain 30fps.
      if (this.embeddedLayers.length === 1 && !this.autoDensityOverride) {
        this.enableAutoDensity();
      }
    }
    
    this.embeddedLayerCache.set(layerKey, embeddedLayer);
    if (this.isNestedInstance) {
      this.updateEmbeddedLayer(api, embeddedLayer);
      this.compositeEmbeddedLayer(api, embeddedLayer);
    }
    // console.log(`✅ Pushed layer to embeddedLayers. Count: ${this.embeddedLayers.length}. Layer ID: ${embeddedLayer.id}`);

    // 🎨 IMMEDIATE PASTE: Paste the embedded layer back to main canvas right after creation
    // This allows any subsequent drawing commands to naturally draw on top
    // Paste and layer creation success debug logs removed for performance
    return embeddedLayer;
  }

  // Clear embedded layer cache (called on reload/initialization)
  clearEmbeddedLayerCache() {
    // 🔄 BUFFER POOLING: Return buffers to pool before clearing
    if (this.embeddedLayers) {
      this.embeddedLayers.forEach(layer => {
        if (layer && layer.buffer) {
          this.returnBufferToPool(layer.buffer, layer.width, layer.height);
        }
      });
    }

    // Clear all caches
    this.embeddedLayers = [];
    this.embeddedLayerCache.clear();
    this.embeddedSourceCache.clear();
    this.embeddedApiCache.clear();

    // 🚀 CLEAR ALPHA CACHE: Clean up alpha-adjusted buffers
    if (this.alphaBufferCache) {
      this.alphaBufferCache.clear();
    }

    // 🛡️ CLEAN POOLS: Remove any potentially detached buffers from pools
    this.cleanBufferPools();
  }

  // 🍞 Clear baked layers (similar to embedded layer clearing)
  clearBakedLayers() {
    // DON'T return buffers to pool - just explicitly clear them and discard
    // This ensures no dirty data persists
    if (this.layer0 && this.layer0.pixels) {
      try {
        this.layer0.pixels.fill(0);
      } catch (e) {
        console.warn("Failed to clear layer0 pixels:", e);
      }
    }

    if (this.burnedBuffer && this.burnedBuffer.pixels) {
      try {
        this.burnedBuffer.pixels.fill(0);
      } catch (e) {
        console.warn("Failed to clear burnedBuffer pixels:", e);
      }
    }

    if (this.bakes && this.bakes.length > 0) {
      for (const bakeLayer of this.bakes) {
        if (bakeLayer && bakeLayer.pixels) {
          try {
            bakeLayer.pixels.fill(0);
          } catch (e) {
            console.warn("Failed to clear bake layer pixels:", e);
          }
        }
      }
    }

    if (this.bakedLayers && this.bakedLayers.length > 0) {
      for (const bakedLayer of this.bakedLayers) {
        if (bakedLayer?.buffer && bakedLayer.buffer.pixels) {
          try {
            bakedLayer.buffer.pixels.fill(0);
          } catch (e) {
            console.warn("Failed to clear bakedLayer buffer pixels:", e);
          }
        }
      }
    }

    // Null out all references
    this.layer0 = null;
    this.burnedBuffer = null;
    this.displayBuffer = null;
    this._burnScrollAccX = 0;
    this._burnScrollAccY = 0;

    // CRITICAL: Clear the arrays by setting length to 0, not replacing with new arrays
    // This ensures any existing references to these arrays see the cleared state
    if (this.bakes) {
      this.bakes.length = 0;
    } else {
      this.bakes = [];
    }
    
    if (this.bakedLayers) {
      this.bakedLayers.length = 0;
    } else {
      this.bakedLayers = [];
    }
    
    this.currentBakeIndex = -1; // Reset bake index
    this.bakeCallCount = 0;
    this.hasBakedContent = false;
    this.suppressDrawingBeforeBake = false;
    this.postBakeLayer = null;
    this.cachedComposite = null;
    this.compositeInvalidated = true;
    this.needsInitialWipe = true;
    
    // Clear the entire buffer pool to ensure no dirty buffers are reused
    if (this.bufferPool) {
      this.bufferPool.clear();
    }
    
    // Only delete from onceExecuted if it exists (it may not be initialized yet in constructor)
    if (this.onceExecuted) {
      this.onceExecuted.delete("bake_call");
    }
  }

  // 🔄 RESPONSIVE CACHE: Check if screen dimensions changed and clear responsive entries
  checkAndClearResponsiveCacheOnReframe(api) {
    if (!api || !api.screen) return false;

    const currentWidth = api.screen.width;
    const currentHeight = api.screen.height;

    // Check if this is the first time or if dimensions have changed significantly
    // Add a small threshold to avoid clearing cache for tiny changes during resize
    const widthChanged = this.lastScreenWidth === null || Math.abs(this.lastScreenWidth - currentWidth) > 2;
    const heightChanged = this.lastScreenHeight === null || Math.abs(this.lastScreenHeight - currentHeight) > 2;

    if (widthChanged || heightChanged) {
      console.log(`📐 Screen dimensions changed significantly: ${this.lastScreenWidth}x${this.lastScreenHeight} → ${currentWidth}x${currentHeight}`);

      // Clear cache entries that depend on screen dimensions
      if (this.embeddedLayerCache) {
        const entriesToDelete = [];
        for (const [key, layer] of this.embeddedLayerCache.entries()) {
          // Look for cache keys that include screen dimensions (contain "_screen")
          if (key.includes('_screen')) {
            entriesToDelete.push(key);
            // Return buffer to pool before deletion
            if (layer && layer.buffer) {
              this.returnBufferToPool(layer.buffer, layer.width, layer.height);
            }
          }
        }

        // Delete the screen-dependent entries
        entriesToDelete.forEach(key => {
          this.embeddedLayerCache.delete(key);
          console.log(`🗑️ Cleared responsive cache entry: ${key}`);
        });

        if (entriesToDelete.length > 0) {
          console.log(`✨ Cleared ${entriesToDelete.length} responsive cache entries for screen resize`);
        }
      }

      // Update tracked dimensions
      this.lastScreenWidth = currentWidth;
      this.lastScreenHeight = currentHeight;

      return true; // Dimensions changed
    }

    return false; // No significant change
  }

  // 🖼️ REFRAME HANDLER: Called when screen dimensions change (called from disk systems)
  onReframe(newWidth, newHeight) {
    console.log(`🖼️ KidLisp received reframe event: ${newWidth}x${newHeight}`);

    // Force clear responsive cache entries regardless of threshold
    if (this.embeddedLayerCache) {
      const entriesToDelete = [];
      for (const [key, layer] of this.embeddedLayerCache.entries()) {
        // Look for cache keys that include screen dimensions (contain "_screen")
        if (key.includes('_screen')) {
          entriesToDelete.push(key);
          // Return buffer to pool before deletion
          if (layer && layer.buffer) {
            this.returnBufferToPool(layer.buffer, layer.width, layer.height);
          }
        }
      }

      // Delete the screen-dependent entries
      entriesToDelete.forEach(key => {
        this.embeddedLayerCache.delete(key);
        console.log(`🗑️ Cleared responsive cache entry on reframe: ${key}`);
      });

      if (entriesToDelete.length > 0) {
        console.log(`✨ Cleared ${entriesToDelete.length} responsive cache entries for reframe`);
      }
    }

    // 🎨 BACKGROUND FILL: Re-apply background color after reframe to cover expanded areas
    // Following the KidLisp first-word principle: wipe layer0 only (base layer)

    // Always try to get the most reliable background color via getBackgroundFillColor
    // This handles all the fallback logic and ensures consistent state
    let bgColor = this.getBackgroundFillColor();

    if (bgColor) {
      console.log(`🎨 Reframe: Wiping layer0 with first-line color:`, bgColor);
      
      // 🍞 FIRST-WORD PRINCIPLE: Only wipe layer0 (the base layer)
      // Bake layers should remain transparent and not be filled with first-line color
      
      if (this.layer0 && this.layer0.pixels) {
        // Manually fill layer0 buffer to avoid bounds errors with wipe
        const color = this.resolveColorToRGBA(bgColor, globalThis.$paintApiUnwrapped || globalThis.$paintApi);
        if (color) {
          const pixels = this.layer0.pixels;
          for (let i = 0; i < pixels.length; i += 4) {
            pixels[i] = color[0];     // R
            pixels[i + 1] = color[1]; // G
            pixels[i + 2] = color[2]; // B
            pixels[i + 3] = color[3] !== undefined ? color[3] : 255; // A
          }
          console.log(`🎨 Reframe: Filled layer0 buffer directly with`, bgColor);
        }
      }
    }
    
    // Update tracked dimensions
    this.lastScreenWidth = newWidth;
    this.lastScreenHeight = newHeight;
  }

  // 🛡️ SAFETY: Clean buffer pools of any detached buffers
  cleanBufferPools() {
    if (!this.bufferPool) return;

    for (const [sizeKey, buffers] of this.bufferPool.entries()) {
      const validBuffers = buffers.filter(buffer => {
        return buffer && buffer.pixels && buffer.pixels.buffer && !buffer.pixels.buffer.detached;
      });

      if (validBuffers.length !== buffers.length) {
        console.log(`🧹 Cleaned ${buffers.length - validBuffers.length} detached buffers from ${sizeKey} pool`);
      }

      if (validBuffers.length > 0) {
        this.bufferPool.set(sizeKey, validBuffers);
      } else {
        this.bufferPool.delete(sizeKey);
      }
    }
  }

  // 🔄 BUFFER POOLING: Return a buffer to the pool for reuse
  returnBufferToPool(buffer, width, height) {
    if (!buffer || !buffer.pixels) return;

    // 🛡️ SAFETY CHECK: Don't pool detached buffers
    if (buffer.pixels.buffer && buffer.pixels.buffer.detached) {
      console.warn('🚨 Refusing to pool detached buffer');
      return;
    }

    const bufferSizeKey = `${width}x${height}`;
    if (!this.bufferPool) {
      this.bufferPool = new Map();
    }

    let pooledBuffers = this.bufferPool.get(bufferSizeKey);

    if (!pooledBuffers) {
      pooledBuffers = [];
      this.bufferPool.set(bufferSizeKey, pooledBuffers);
    }

    // Increase pool size for commonly used buffer sizes
    const maxPoolSize = (width * height > 100000) ? 2 : 8; // Larger buffers get smaller pools

    if (pooledBuffers.length < maxPoolSize) {
      // Fast buffer clear using fill
      try {
        buffer.pixels.fill(0);
        pooledBuffers.push(buffer);
      } catch (error) {
        console.warn('🚨 Failed to clear buffer for pooling:', error);
      }
    }
  }

  // 🚀 OPTIMIZED BUFFER CREATION: Use pooling and faster allocation
  createOrReuseBuffer(width, height) {
    const bufferSizeKey = `${width}x${height}`;
    const pooledBuffers = this.bufferPool?.get(bufferSizeKey);

    if (pooledBuffers && pooledBuffers.length > 0) {
      const buffer = pooledBuffers.pop();

      // 🛡️ SAFETY CHECK: Ensure buffer is not detached
      if (buffer.pixels && buffer.pixels.buffer && !buffer.pixels.buffer.detached) {
        buffer.width = width;
        buffer.height = height;
        buffer.pixels.fill(0);
        return buffer;
      }

      console.warn('🚨 Discarded detached buffer from pool');
    }

    return {
      width,
      height,
      pixels: new Uint8ClampedArray(width * height * 4)
    };
  }

  // 🔥 Scroll all persistent layers (layer0 + bakes) after burn.
  // Uses its own accumulator to avoid interfering with graph.mjs's shared one.
  _scrollPersistentLayers(api, dx, dy) {
    if (!this._burnScrollAccX) this._burnScrollAccX = 0;
    if (!this._burnScrollAccY) this._burnScrollAccY = 0;
    this._burnScrollAccX += dx;
    this._burnScrollAccY += dy;
    const intDx = Math.trunc(this._burnScrollAccX);
    const intDy = Math.trunc(this._burnScrollAccY);
    this._burnScrollAccX -= intDx;
    this._burnScrollAccY -= intDy;
    if (intDx === 0 && intDy === 0) return;

    const layers = [];
    if (this.layer0?.pixels) layers.push(this.layer0);
    if (this.bakes) {
      for (const b of this.bakes) {
        if (b?.pixels) layers.push(b);
      }
    }
    for (const buf of layers) {
      api.page(buf);
      api.resetScrollState?.();
      api.scroll(intDx, intDy); // integer → no accumulator remainder
    }
    // Restore page to burnedBuffer
    api.page(this.burnedBuffer);
  }

  // 🔥 Spin/smoothspin all persistent layers after burn.
  _spinPersistentLayers(api, args, smooth = false) {
    const layers = [];
    if (this.layer0?.pixels) layers.push(this.layer0);
    if (this.bakes) {
      for (const b of this.bakes) {
        if (b?.pixels) layers.push(b);
      }
    }
    for (const buf of layers) {
      api.page(buf);
      if (smooth) {
        api.smoothSpin(...args);
      } else {
        api.spin(...args);
      }
    }
    // Restore page to burnedBuffer
    api.page(this.burnedBuffer);
  }

  // Helper function to paste a buffer with alpha blending
  // 🚀 ULTRA-OPTIMIZED: Pre-cache alpha buffers and use fast paths
  pasteWithAlpha(api, sourceBuffer, x, y, alpha, respectSourceAlpha = true) {
    // console.log(`🖌️ pasteWithAlpha called: x=${x}, y=${y}, alpha=${alpha}, respectSourceAlpha=${respectSourceAlpha}`);
    if (!sourceBuffer || !sourceBuffer.pixels || !api.screen || !api.screen.pixels) {
      return; // Silent fail for performance
    }

    // 🛡️ SAFETY CHECK: Ensure source buffer is not detached
    if (sourceBuffer.pixels.buffer && sourceBuffer.pixels.buffer.detached) {
      console.warn('🚨 Attempted to paste from detached buffer, skipping');
      return;
    }

    // 🛡️ DIMENSION CHECK: Abort only when completely off-screen
    const destWidth = api.screen.width;
    const destHeight = api.screen.height;
    const noHorizontalOverlap = x >= destWidth || x + sourceBuffer.width <= 0;
    const noVerticalOverlap = y >= destHeight || y + sourceBuffer.height <= 0;
    if (noHorizontalOverlap || noVerticalOverlap) {
      return;
    }

    // 🎯 ULTRA-FAST PATH: Direct paste for opaque layers
    // Skip transparency checks when caller explicitly does not care about source alpha
    if (alpha === 255 && !respectSourceAlpha) {
      if (api.paste) {
        api.paste(sourceBuffer, x, y);
      } else {
        this.fastDirectPaste(api, sourceBuffer, x, y);
      }
      return;
    }

    if (alpha === 255 && respectSourceAlpha) {
      // Check if source has any transparent pixels that we need to preserve
      let hasTransparency = false;
      const pixels = sourceBuffer.pixels;
      for (let i = 3; i < pixels.length; i += 4) {
        if (pixels[i] < 255) {
          hasTransparency = true;
          break;
        }
      }

      if (!hasTransparency) {
        if (api.paste) {
          api.paste(sourceBuffer, x, y);
        } else {
          this.fastDirectPaste(api, sourceBuffer, x, y);
        }
        return;
      }
      // Fall through to proper alpha blending when transparency exists
    }

    // 🚀 CACHE ALPHA BUFFERS: Reuse alpha-adjusted buffers to avoid repeated allocations
    const alphaBufferKey = `${sourceBuffer.width}x${sourceBuffer.height}_${alpha}`;
    if (!this.alphaBufferCache) {
      this.alphaBufferCache = new Map();
    }

    let cachedAlphaBuffer = this.alphaBufferCache.get(alphaBufferKey);

    // Only create new buffer if not cached or source changed
    if (!cachedAlphaBuffer || this.needsAlphaBufferUpdate(sourceBuffer, cachedAlphaBuffer)) {
      // Reuse buffer if possible, otherwise create new one
      if (cachedAlphaBuffer && cachedAlphaBuffer.pixels.length === sourceBuffer.pixels.length) {
        // Reuse existing buffer
        this.updateAlphaBuffer(sourceBuffer, cachedAlphaBuffer, alpha);
      } else {
        // Create new buffer
        cachedAlphaBuffer = {
          width: sourceBuffer.width,
          height: sourceBuffer.height,
          pixels: new Uint8ClampedArray(sourceBuffer.pixels.length),
          sourceHash: this.quickPixelHash(sourceBuffer.pixels),
          alpha: alpha
        };
        this.updateAlphaBuffer(sourceBuffer, cachedAlphaBuffer, alpha);
        this.alphaBufferCache.set(alphaBufferKey, cachedAlphaBuffer);
      }
    }

    // Use proper alpha blending - force fallback for true alpha compositing
    this.fallbackPasteWithAlpha(api, sourceBuffer, x, y, alpha);
  }

  // 🚀 Check if alpha buffer needs updating (avoids expensive pixel operations)
  needsAlphaBufferUpdate(sourceBuffer, cachedBuffer) {
    if (!cachedBuffer || !cachedBuffer.sourceHash) return true;

    // 🛡️ SAFETY CHECK: Ensure cached buffer is not detached
    if (!cachedBuffer.pixels || !cachedBuffer.pixels.buffer || cachedBuffer.pixels.buffer.detached) {
      return true; // Force recreation if buffer is detached
    }

    // Use quick hash comparison instead of full pixel comparison
    const currentHash = this.quickPixelHash(sourceBuffer.pixels);
    return currentHash !== cachedBuffer.sourceHash;
  }

  // 🚀 Update alpha buffer with optimized SIMD-style operations where possible
  updateAlphaBuffer(sourceBuffer, targetBuffer, alpha) {
    const alphaFactor = alpha / 255.0;
    const src = sourceBuffer.pixels;
    const dst = targetBuffer.pixels;
    const len = src.length;

    // Process 4 pixels at a time for better cache efficiency
    let i = 0;
    for (; i < len - 15; i += 16) {
      // Pixel 1
      dst[i] = src[i];
      dst[i + 1] = src[i + 1];
      dst[i + 2] = src[i + 2];
      dst[i + 3] = src[i + 3] * alphaFactor;

      // Pixel 2
      dst[i + 4] = src[i + 4];
      dst[i + 5] = src[i + 5];
      dst[i + 6] = src[i + 6];
      dst[i + 7] = src[i + 7] * alphaFactor;

      // Pixel 3
      dst[i + 8] = src[i + 8];
      dst[i + 9] = src[i + 9];
      dst[i + 10] = src[i + 10];
      dst[i + 11] = src[i + 11] * alphaFactor;

      // Pixel 4
      dst[i + 12] = src[i + 12];
      dst[i + 13] = src[i + 13];
      dst[i + 14] = src[i + 14];
      dst[i + 15] = src[i + 15] * alphaFactor;
    }

    // Handle remaining pixels
    for (; i < len; i += 4) {
      dst[i] = src[i];
      dst[i + 1] = src[i + 1];
      dst[i + 2] = src[i + 2];
      dst[i + 3] = src[i + 3] * alphaFactor;
    }

    // Update metadata
    targetBuffer.sourceHash = this.quickPixelHash(src);
    targetBuffer.alpha = alpha;
  }

  // 🚀 Optimized direct paste without API overhead
  fastDirectPaste(api, sourceBuffer, x, y) {
    const src = sourceBuffer.pixels;
    const dst = api.screen.pixels;
    const srcW = sourceBuffer.width;
    const srcH = sourceBuffer.height;
    const dstW = api.screen.width;
    const dstH = api.screen.height;

    // Calculate bounds once
    const startX = Math.max(0, x);
    const startY = Math.max(0, y);
    const endX = Math.min(dstW, x + srcW);
    const endY = Math.min(dstH, y + srcH);

    // Early exit for out-of-bounds
    if (startX >= endX || startY >= endY) return;

    // Row-wise copying for better cache performance
    for (let dy = startY; dy < endY; dy++) {
      const srcY = dy - y;
      const srcRowStart = srcY * srcW * 4;
      const dstRowStart = dy * dstW * 4;

      for (let dx = startX; dx < endX; dx++) {
        const srcX = dx - x;
        const srcIdx = srcRowStart + srcX * 4;
        const dstIdx = dstRowStart + dx * 4;

        // Copy RGBA values
        dst[dstIdx] = src[srcIdx];
        dst[dstIdx + 1] = src[srcIdx + 1];
        dst[dstIdx + 2] = src[srcIdx + 2];
        dst[dstIdx + 3] = src[srcIdx + 3];
      }
    }
  }

  // Fallback manual alpha blending for when graph.paste is not available
  fallbackPasteWithAlpha(api, sourceBuffer, x, y, alpha) {
    const srcPixels = sourceBuffer.pixels;
    const dstPixels = api.screen.pixels;
    const srcWidth = sourceBuffer.width;
    const srcHeight = sourceBuffer.height;
    const dstWidth = api.screen.width;
    const dstHeight = api.screen.height;

    // 🚨 CRITICAL: If source and destination are the same buffer, we can't blend in-place
    if (srcPixels === dstPixels || srcPixels?.buffer === dstPixels?.buffer) {
      console.warn(`⚠️ SKIPPING PASTE: Source and destination buffers are the same! This would cause self-overwrite.`);
      return;
    }

    // Normalize alpha to 0-1 range
    const alphaFactor = alpha / 255.0;

    // Clamp destination area to screen bounds
    const startX = Math.max(0, x);
    const startY = Math.max(0, y);
    const endX = Math.min(dstWidth, x + srcWidth);
    const endY = Math.min(dstHeight, y + srcHeight);

    // Optimized row-wise blending for better cache performance
    let pixelsProcessed = 0;
    for (let dy = startY; dy < endY; dy++) {
      const srcY = dy - y;
      if (srcY < 0 || srcY >= srcHeight) continue;

      for (let dx = startX; dx < endX; dx++) {
        pixelsProcessed++;
        const srcX = dx - x;
        if (srcX < 0 || srcX >= srcWidth) continue;

        const srcIndex = (srcY * srcWidth + srcX) * 4;
        const dstIndex = (dy * dstWidth + dx) * 4;
        let srcA = srcPixels[srcIndex + 3];

        // Some KidLisp layers never set alpha but still draw RGB; treat them as opaque
        if (srcA === 0) {
          const hasColor = srcPixels[srcIndex] !== 0 ||
            srcPixels[srcIndex + 1] !== 0 ||
            srcPixels[srcIndex + 2] !== 0;
          if (!hasColor) {
            continue; // Truly transparent pixel
          }
          srcA = 255; // Promote color-only pixels to opaque so global alpha works
        }

        // Fast path for fully opaque pixels
        if (alphaFactor === 1.0 && srcA === 255) {
          dstPixels[dstIndex] = srcPixels[srcIndex];
          dstPixels[dstIndex + 1] = srcPixels[srcIndex + 1];
          dstPixels[dstIndex + 2] = srcPixels[srcIndex + 2];
          dstPixels[dstIndex + 3] = 255;
        } else {
          // Alpha blend using bit shifts for performance (similar to graph.mjs)
          const effectiveAlpha = (srcA * alphaFactor + 1) | 0; // Convert to int

          // 🚨 FIX: Handle transparent destination correctly to avoid double-darkening
          // If destination is fully transparent, just copy the source color and set alpha
          if (dstPixels[dstIndex + 3] === 0) {
            dstPixels[dstIndex] = srcPixels[srcIndex];
            dstPixels[dstIndex + 1] = srcPixels[srcIndex + 1];
            dstPixels[dstIndex + 2] = srcPixels[srcIndex + 2];
            dstPixels[dstIndex + 3] = effectiveAlpha;
          } else {
            const invAlpha = 256 - effectiveAlpha;

            dstPixels[dstIndex] = (effectiveAlpha * srcPixels[srcIndex] + invAlpha * dstPixels[dstIndex]) >> 8;
            dstPixels[dstIndex + 1] = (effectiveAlpha * srcPixels[srcIndex + 1] + invAlpha * dstPixels[dstIndex + 1]) >> 8;
            dstPixels[dstIndex + 2] = (effectiveAlpha * srcPixels[srcIndex + 2] + invAlpha * dstPixels[dstIndex + 2]) >> 8;
            dstPixels[dstIndex + 3] = Math.min(255, dstPixels[dstIndex + 3] + effectiveAlpha);
          }
        }
      }
    }
    // console.log(`🖌️ fallbackPasteWithAlpha processed ${pixelsProcessed} pixels`);
  }

  // Fast pixel hash for change detection (samples key pixels to avoid full buffer comparison)
  quickPixelHash(pixels) {
    if (!pixels || pixels.length === 0) return 0;

    let hash = 0;
    const len = pixels.length;

    // Sample every 64th pixel for speed (still gives good change detection)
    for (let i = 0; i < len; i += 64) {
      hash = ((hash << 5) - hash + pixels[i]) | 0; // Simple hash combining sampled pixels
    }

    return hash;
  }

  // Render and update embedded layers each frame
  renderEmbeddedLayers(api) {
    // 🔍 DEBUG: Log embedded layers status
    if (!this.embeddedLayers || this.embeddedLayers.length === 0) {

      return;
    }

    // 🚀 REFRAME OPTIMIZATION: Skip expensive re-evaluation during reframe operations
    const currentScreenSize = `${api.screen?.width || 0}x${api.screen?.height || 0}`;
    if (this.lastScreenSize && this.lastScreenSize !== currentScreenSize) {
      const timeSinceLastResize = performance.now() - (this.lastResizeTime || 0);
      if (timeSinceLastResize < 100) { // Within 100ms of a resize
        // Just re-paste existing layers without re-evaluation for performance
        if (this.embeddedLayers) {
          this.embeddedLayers.forEach(embeddedLayer => {
            if (embeddedLayer && embeddedLayer.buffer && api.paste) {
              this.pasteWithAlpha(api, embeddedLayer.buffer, embeddedLayer.x, embeddedLayer.y, embeddedLayer.alpha);
            }
          });
        }
        return;
      }
    }
    this.lastScreenSize = currentScreenSize;
    this.lastResizeTime = performance.now();

    // � FRAME-BASED OPTIMIZATION: Skip complex renders when too frequent
    const layerCount = this.embeddedLayers.length;
    if (layerCount > 3 && performance.now() - (this.lastComplexRender || 0) < 16) {
      // For multiple layers, limit to 60fps to prevent slowdown
      return;
    }

    if (layerCount > 3) {
      this.lastComplexRender = performance.now();
    }

    // �️ PERIODIC CLEANUP: Clean buffer pools occasionally to prevent detached buffer accumulation
    if (api.frame && api.frame % 300 === 0) { // Every 5 seconds at 60fps
      this.cleanBufferPools();
      
      // 🎯 Also clean up orphaned embedded layers that are no longer in the cache
      if (this.embeddedLayers && this.embeddedLayerCache) {
        const initialCount = this.embeddedLayers.length;
        this.embeddedLayers = this.embeddedLayers.filter(layer => {
          if (!layer.cacheId) return true; // Keep layers without cacheId
          const inCache = this.embeddedLayerCache.has(layer.cacheId);
          if (!inCache && layer.buffer) {
            this.returnBufferToPool(layer.buffer, layer.width, layer.height);
          }
          return inCache;
        });
        if (this.embeddedLayers.length < initialCount) {
          console.log(`🧹 Cleaned up ${initialCount - this.embeddedLayers.length} orphaned embedded layers`);
        }
      }
    }

    // �🚀 BATCH OPTIMIZATION: Pre-calculate frame value once
    const frameValue = api.frame || this.frameCount || 0;

    // Update and composite each embedded layer (render in correct order: 0, 1, 2...)
    if (this.embeddedLayers) {
      this.embeddedLayers.forEach((embeddedLayer, index) => {
        if (embeddedLayer && embeddedLayer.kidlispInstance && embeddedLayer.buffer) {

          // Check timing context visibility (fast path)
          if (embeddedLayer.timingContext) {
            const timingCtx = embeddedLayer.timingContext;
            const currentIndex = this.sequenceCounters.get(timingCtx.timingKey);
            if (currentIndex !== undefined && currentIndex !== timingCtx.argumentIndex) {
              return; // Skip invisible layers
            }
          }

          // Always evaluate — dirty-check optimization was causing black frames in bundles
          const shouldEvaluate = true;

          try {
            this.renderSingleLayer(api, embeddedLayer, frameValue, shouldEvaluate);
          } catch (error) {
            // Silent error recovery
            console.error("Error rendering embedded layer:", error);
          }
        }
      });
    }
  }

  // 🚀 OPTIMIZED: Determine if layer needs evaluation (dirty checking)
  shouldLayerEvaluate(embeddedLayer, frameValue) {
    // Always evaluate if never been evaluated
    if (!embeddedLayer.hasBeenEvaluated) {
      // console.log(`🔄 shouldLayerEvaluate: First evaluation for layer ${embeddedLayer.originalCacheId || embeddedLayer.id}`);
      return true;
    }

    // Skip if evaluated this exact frame already
    if (embeddedLayer.lastFrameEvaluated === frameValue) {
      // console.log(`🔄 shouldLayerEvaluate: Already evaluated this frame ${frameValue} for layer ${embeddedLayer.originalCacheId || embeddedLayer.id}`);
      return false;
    }

    // Check for dynamic content in source (check multiple places)
    const source = embeddedLayer.kidlispInstance.source || embeddedLayer.sourceCode || embeddedLayer.source || '';
    // console.log(`🔄 shouldLayerEvaluate: Checking source for layer ${embeddedLayer.originalCacheId || embeddedLayer.id}:`, source);

    // Check for timing expressions like "0.1s...", "1s!", "0.5s" which are animation triggers
    const hasTimingExpression = /\d+\.?\d*[s]\.\.\.?|\d+\.?\d*[s]!/.test(source);
    
    const hasDynamicContent = hasTimingExpression ||
      source.includes('frame') ||
      source.includes('scroll') ||
      source.includes('flip') ||
      source.includes('clock') ||
      source.includes('pen') ||
      source.includes('mouse') ||
      source.includes('key') ||
      source.includes('touch') ||
      source.includes('tap') ||
      source.includes('random') ||
      source.includes('spin') ||
      source.includes('wiggle') ||
      source.includes('fade') ||
      source.includes('sort') ||
      source.includes('noise');

    // console.log(`🔄 shouldLayerEvaluate: hasDynamicContent=${hasDynamicContent}, hasTimingExpression=${hasTimingExpression} for layer ${embeddedLayer.originalCacheId || embeddedLayer.id}`);

    // If has dynamic content (including timing expressions), always evaluate
    if (hasDynamicContent) {
      return true;
    }

    // Static piece with known source — no need to re-evaluate after first render
    if (source) {
      return false;
    }

    // Source is empty (caching issue) — force re-evaluation once per 10 frames as safety net
    return frameValue % 10 === 0;
  }

  // 🚀 OPTIMIZED: Render single layer with minimal overhead
  renderSingleLayer(api, embeddedLayer, frameValue, shouldEvaluate) {
    // 🔥 REFRAME PERFORMANCE: Skip expensive re-evaluation during rapid screen changes
    const currentScreenSize = `${api.screen?.width || 0}x${api.screen?.height || 0}`;
    const timeSinceLastRender = performance.now() - (embeddedLayer.lastRenderTime || 0);

    if (this.lastScreenSize && this.lastScreenSize !== currentScreenSize && timeSinceLastRender < 50) {
      // During rapid screen size changes, just re-paste existing buffer
      if (embeddedLayer.buffer && api.paste) {
        this.pasteWithAlpha(api, embeddedLayer.buffer, embeddedLayer.x, embeddedLayer.y, embeddedLayer.alpha);
      }
      return;
    }

    embeddedLayer.lastRenderTime = performance.now();

    // Switch to embedded buffer
    api.page(embeddedLayer.buffer);

    // Update frame counters
    if (!embeddedLayer.localFrameCount) {
      embeddedLayer.localFrameCount = 0;
    }
    embeddedLayer.localFrameCount += 1;

      // CRITICAL: Each embedded layer needs its own independent timeline
      embeddedLayer.kidlispInstance.frameCount = embeddedLayer.localFrameCount;
      embeddedLayer.kidlispInstance.frameCounter = embeddedLayer.localFrameCount;
      
      // 🎨 Mark as embedded so wipe() becomes a no-op (embedded buffers should accumulate)
      embeddedLayer.kidlispInstance.isEmbeddedLayer = true;

      // Ensure timing state
      if (!embeddedLayer.kidlispInstance.timingStates) {
        embeddedLayer.kidlispInstance.timingStates = new Map();
      }    if (shouldEvaluate) {
      // Get optimized API for this layer
      const embeddedApi = this.getOptimizedLayerApi(embeddedLayer, api);

      // Switch to embedded buffer for drawing (embedded buffer already persists like layer0)
      api.page(embeddedLayer.buffer);
      api.screen.pixels = embeddedLayer.buffer.pixels;

      // Update frame-dependent properties
      embeddedApi.frame = embeddedLayer.localFrameCount;
      embeddedApi.screen.pixels = embeddedLayer.buffer.pixels;
      embeddedApi.width = embeddedLayer.width;
      embeddedApi.height = embeddedLayer.height;

      // 🎨 First-word color: bake firstLineColor into the embedded buffer ONCE,
      // mirroring how layer0 is seeded in standalone pieces. Calling api.wipe
      // directly invokes the BIOS wipe which renders fade:/p0/p1/rainbow/zebra
      // gradients at the embedded buffer's dimensions. Doing this once per
      // buffer lifecycle preserves accumulation effects (scroll, etc.) on
      // subsequent frames. Resets when source/buffer changes.
      if (
        !embeddedLayer.firstLineColorApplied &&
        embeddedLayer.kidlispInstance.firstLineColor
      ) {
        try {
          api.wipe(embeddedLayer.kidlispInstance.firstLineColor);
        } catch (err) {
          console.warn(
            "⚠️ embedded first-line wipe failed:",
            err?.message,
          );
        }
        embeddedLayer.firstLineColorApplied = true;
      }

      // Update environment efficiently
      const localEnv = embeddedLayer.kidlispInstance.localEnv;
      localEnv.frame = embeddedLayer.localFrameCount;
      localEnv.scroll = frameValue % (embeddedLayer.width + embeddedLayer.height);

      // Execute the code
      const scrollNodesInAST = Array.isArray(embeddedLayer.parsedCode) ?
        embeddedLayer.parsedCode.filter(node => {
          // Check for direct scroll function calls (lists with 'scroll' as first element)
          if (node && typeof node === 'object' && node.type === 'list' &&
            node.value && node.value[0] && node.value[0].value === 'scroll') {
            return true;
          }

          // Check for timing expressions containing scroll
          if (Array.isArray(node)) {
            // Check if this is a timing expression like ["2s...", ["scroll", 1, 0, -1]]
            if (node.length > 1 && typeof node[0] === 'string' && /^\d*\.?\d+[s]\.\.\.?$/.test(node[0])) {
              // Check if any following elements contain scroll
              return node.slice(1).some(elem => {
                if (Array.isArray(elem) && elem.length > 0 && elem[0] === 'scroll') {
                  return true;
                }
                return false;
              });
            }

            // Check for scroll function calls directly in arrays
            if (node.length > 0 && node[0] === 'scroll') {
              return true;
            }
          }

          return false;
        }).length : 0;

      // 🎬 CRITICAL: Reset the wipe flag before each frame evaluation
      // This allows animated embedded pieces to wipe and redraw each frame
      embeddedLayer.kidlispInstance.embeddedLayerWipedOnce = false;

      embeddedLayer.kidlispInstance.evaluate(
        embeddedLayer.parsedCode,
        embeddedApi,
        localEnv
      );

      // CRITICAL: Save persistent timing state after execution
      const layerCacheKey = `${embeddedLayer.cacheId}_timing`;
      if (this.embeddedLayerCache) {
        this.embeddedLayerCache.set(layerCacheKey, {
          frameCount: embeddedLayer.kidlispInstance.frameCount,
          frameCounter: embeddedLayer.kidlispInstance.frameCounter,
          lastSecondExecutions: embeddedLayer.kidlispInstance.lastSecondExecutions 
            ? Array.from(embeddedLayer.kidlispInstance.lastSecondExecutions) 
            : [],
          sequenceCounters: Array.from(embeddedLayer.kidlispInstance.sequenceCounters || []),
          timingStates: Array.from(embeddedLayer.kidlispInstance.timingStates || []),
          randomState: embeddedLayer.kidlispInstance.randomState
        });
      }

      embeddedLayer.hasBeenEvaluated = true;
      embeddedLayer.lastFrameEvaluated = frameValue;
    }

    // 🍞 CRITICAL: Switch back to layer0 (the main screen buffer)
    // NOT api.screen which is still pointing to the embedded buffer!
    api.page(this.layer0);
    // Manual pixels assignment needed (same reason as bake buffers)
    api.screen.pixels = this.layer0.pixels;

    // ⚠️ DON'T paste embedded layers here - they're composited later in Step 3
    // Pasting here would contaminate layer0 and cause it to be pasted over the embedded layers
    // this.pasteWithAlpha(api, embeddedLayer.buffer, embeddedLayer.x, embeddedLayer.y, embeddedLayer.alpha);
  }

  // 🚀 CACHE OPTIMIZED API: Minimal API object creation
  getOptimizedLayerApi(embeddedLayer, api) {
    const cacheKey = `${embeddedLayer.width}x${embeddedLayer.height}`;

    // SIMPLIFIED: Don't use complex caching, just create a working API each time
    // Create a simple API that just passes through to the main API
    // This is much simpler than the complex wrapper system
    const globalEnv = this.getGlobalEnv();
    const embeddedApi = {
      // Include KidLisp functions from global environment
      ...globalEnv,

      text: api.text,
      inkrn: api.inkrn,

      // Include system context for functions like 'painting'
      system: api.system,

      // Direct passthrough of most functions to main API
      page: (...args) => api.page(...args),
      line: (...args) => api.line(...args),
      ink: (...args) => api.ink(...args),
      wipe: (...args) => {
        // Cache the wipe result for embedded layers — if the same wipe args are used
        // every frame (e.g. a gradient fill), restore from snapshot instead of recomputing.
        // Only cache wipes with actual color args (skip empty/erase wipes).
        // Skip caching for dynamic colors (rainbow, zebra) that change each frame.
        const argsStr = args.length > 0 ? JSON.stringify(args) : "";
        const hasDynamicColor = argsStr.includes('rainbow') || argsStr.includes('zebra');
        if (args.length > 0 && embeddedLayer.hasBeenEvaluated && !hasDynamicColor) {
          if (!embeddedLayer._wipeCache) embeddedLayer._wipeCache = {};
          const cache = embeddedLayer._wipeCache;

          if (cache.key === argsStr && cache.snapshot &&
              cache.width === embeddedLayer.width && cache.height === embeddedLayer.height) {
            embeddedLayer.buffer.pixels.set(cache.snapshot);
            return;
          }

          api.wipe(...args);
          const px = embeddedLayer.buffer.pixels;
          if (px && px.length > 0) {
            cache.snapshot = new Uint8ClampedArray(px);
            cache.key = argsStr;
            cache.width = embeddedLayer.width;
            cache.height = embeddedLayer.height;
          }
          return;
        }

        api.wipe(...args);
      },
      circle: (...args) => api.circle(...args),
      tri: (...args) => api.tri(...args),
      box: (...args) => api.box(...args),
      point: (...args) => api.point(...args),
      poly: (...args) => api.poly(...args),
      paste: (...args) => api.paste(...args),
      stamp: (...args) => api.stamp(...args),
      write: (...args) => api.write(...args),
      flood: (...args) => api.flood(...args),

      // IMPORTANT: For scroll, call the main API function directly
      // No complex wrapper system - just execute scroll immediately
      scroll: (...args) => {
        if (typeof api.scroll === "function") {
          return api.scroll(...args);
        }
      },

      // IMPORTANT: Add missing transform functions that embedded pieces need
      spin: (...args) => {
        if (typeof api.spin === "function") {
          return api.spin(...args);
        }
      },
      resetSpin: (...args) => {
        if (typeof api.resetSpin === "function") {
          return api.resetSpin(...args);
        }
      },
      smoothspin: (...args) => {
        if (typeof api.smoothspin === "function") {
          return api.smoothspin(...args);
        }
      },
      zoom: (...args) => {
        if (typeof api.zoom === "function") {
          return api.zoom(...args);
        }
      },
      flip: (...args) => {
        if (typeof api.flip === "function") {
          return api.flip(...args);
        }
      },
      blur: (...args) => {
        if (typeof api.blur === "function") {
          return api.blur(...args);
        }
      },
      contrast: (...args) => {
        if (typeof api.contrast === "function") {
          return api.contrast(...args);
        }
      },

      // Screen properties
      screen: {
        width: embeddedLayer.width,
        height: embeddedLayer.height,
        pixels: null // Updated per render
      },
      width: embeddedLayer.width,
      height: embeddedLayer.height,
      frame: 0, // Updated per render
      
      // 🚨 CRITICAL: Include clock API for timing expressions in embedded layers
      clock: api.clock,

      // 🚨 FIX: Override globalEnv.fps from the spread above.
      // globalEnv.fps calls api.fps(targetFps) — if api.fps is globalEnv.fps (from the
      // spread), it recurses with one arg causing fps(number, undefined) → args crash.
      // Use the BIOS api.fps directly so the call resolves correctly.
      fps: typeof api.fps === "function" ? api.fps : undefined
    };

    return embeddedApi;
  }

  // Check if an embedded layer should execute this frame based on its timing patterns
  shouldLayerExecuteThisFrame(api, embeddedLayer) {
    if (!embeddedLayer.sourceCode) {
      return true; // No source code, always execute
    }

    // Parse the source to find timing expressions
    const timingExpressions = this.extractTimingExpressions(embeddedLayer.sourceCode);

    if (timingExpressions.length === 0) {
      return true; // No timing expressions, always execute
    }

    // Check each timing expression to see if any should execute this frame
    for (const timingExpr of timingExpressions) {
      if (this.evaluateTimingExpression(api, timingExpr)) {
        // Timing condition met debug log removed for performance
        return true;
      }
    }

    return false; // No timing conditions were met
  }

  // Extract timing expressions like "3s...", "0.25s..." from source code
  extractTimingExpressions(sourceCode) {
    const expressions = [];
    // Match patterns like (3s...) or (0.25s... something)
    const timingRegex = /\(\s*(\d+(?:\.\d+)?[s]\.\.\.)/g;
    let match;

    while ((match = timingRegex.exec(sourceCode)) !== null) {
      expressions.push(match[1]); // Extract the timing part like "3s..."
    }

    return expressions;
  }

  // 🚀 EMBEDDED ENVIRONMENT: Simplified functions for embedded layers (no deferred execution)
  getSimpleEmbeddedEnv(api) {
    return {
      // Time function for clock expressions (provides both clock.time and time)
      time: () => {
        if (api.clock && api.clock.time) {
          return api.clock.time();
        }
        return new Date();
      }
    };
  }

  // Evaluate a timing expression using the parent's timing state
  evaluateTimingExpression(api, timingExpr) {
    // Extract the interval from expressions like "3s..." or "0.25s..."
    const match = timingExpr.match(/^(\d+(?:\.\d+)?)s\.\.\.$/);
    if (!match) {
      return true; // Invalid pattern, default to execute
    }

    const interval = parseFloat(match[1]);
    const timingKey = timingExpr + "_1"; // Use same key format as main timing system

    // Get current time
    const clockResult = api.clock?.time();
    if (!clockResult) {
      return true; // No clock, default to execute
    }

    const currentTimeMs = clockResult.getTime ? clockResult.getTime() : Date.now();
    const currentTime = currentTimeMs / 1000;

    // Use the parent KidLisp instance's timing state
    if (!this.lastSecondExecutions.hasOwnProperty(timingKey)) {
      // First execution - always execute and record time
      this.lastSecondExecutions[timingKey] = currentTime;
      return true;
    }

    const lastExecution = this.lastSecondExecutions[timingKey];
    const diff = currentTime - lastExecution;

    // Check if enough time has passed for this timing interval
    if (diff >= interval) { // No tolerance - exact timing
      this.lastSecondExecutions[timingKey] = currentTime;
      return true;
    }

    return false;
  }

  // Check if a timing pattern should be active (without executing the layer)
  checkTimingActive(api, timingPattern) {
    // For now, always return true - let the layer itself handle timing
    // This is a placeholder for more sophisticated timing detection
    return true;
  }

  // Extract timing pattern from embedded layer source code
  extractTimingPattern(sourceCode) {
    if (!sourceCode) return null;

    // Look for timing patterns like "3s...", "1s...", "0.25s..."
    const timingMatch = sourceCode.match(/(\d+(?:\.\d+)?[s]\.\.\.)/);
    return timingMatch ? timingMatch[1] : null;
  }

  // 🚀 PROGRAMMATIC EMBEDDED LAYER CREATION
  // Create an embedded layer programmatically (for JavaScript API calls)
  // This uses the same pipeline as $code embedded layers for consistency
  createProgrammaticEmbeddedLayer(source, x, y, width, height, options = {}) {
    // Generate a unique cache ID for this programmatic layer
    const cacheId = `prog_${Date.now()}_${Math.random().toString(36).substr(2, 9)}`;

    console.log(`🔧 Creating programmatic embedded layer: ${cacheId}`, {
      bounds: `${x},${y} ${width}x${height}`,
      sourceLength: source.length,
      options
    });

    // Initialize embedded layers array if needed
    if (!this.embeddedLayers) {
      this.embeddedLayers = [];
    }

    // Create a new KidLisp instance for this layer
    const kidlispInstance = new KidLisp({ execution: this.execution?.fork(`programmatic:${this.embeddedLayers.length}:${source}`) });
    kidlispInstance.isEmbeddedContext = true;
    kidlispInstance.isNestedInstance = options.isNestedInstance !== false; // Default to true
    kidlispInstance.embeddedContext = { x, y, width, height };

    // Parse the source code
    let parsedCode;
    try {
      parsedCode = kidlispInstance.parse(source);
    } catch (error) {
      console.error(`❌ Failed to parse programmatic layer ${cacheId}:`, error);
      return null;
    }

    // Create a buffer for this layer
    const buffer = {
      width: width,
      height: height,
      pixels: new Uint8ClampedArray(width * height * 4)
    };

    // Create the embedded layer object using same structure as $code layers
    const embeddedLayer = {
      id: `prog_${Date.now()}_${Math.random().toString(36).substr(2, 9)}`, // Unique ID for each layer
      cacheId: cacheId,
      x: x,
      y: y,
      width: width,
      height: height,
      buffer: buffer,
      source: source,
      parsedCode: parsedCode,
      kidlispInstance: kidlispInstance,
      localFrameCount: 0,
      hasBeenEvaluated: false,
      lastFrameEvaluated: -1,
      alpha: options.alpha || 255,
      timingPattern: this.extractTimingPattern(source),
      isProgrammatic: true // Mark as programmatically created
    };

    // Ensure embeddedLayers is initialized before pushing
    if (!this.embeddedLayers) {
      console.log("🚨 embeddedLayers was null during programmatic push, reinitializing to empty array");
      this.embeddedLayers = [];
    }

    // Add to embedded layers array
    this.embeddedLayers.push(embeddedLayer);

    console.log(`✅ Created programmatic embedded layer ${cacheId}, total layers: ${this.embeddedLayers.length}`);

    return cacheId;
  }

  // Remove a programmatic embedded layer
  removeProgrammaticEmbeddedLayer(cacheId) {
    if (!this.embeddedLayers) return false;

    const initialLength = this.embeddedLayers.length;
    this.embeddedLayers = this.embeddedLayers.filter(layer =>
      !(layer.isProgrammatic && layer.cacheId === cacheId)
    );

    const removed = this.embeddedLayers.length < initialLength;
    if (removed) {
      console.log(`🗑️ Removed programmatic embedded layer ${cacheId}`);
    }

    return removed;
  }

  // Update a single embedded layer (for nested embedding)
  // Returns true if the layer should be rendered/visible this frame
  updateEmbeddedLayer(api, embeddedLayer) {
    if (!embeddedLayer || !embeddedLayer.kidlispInstance || !embeddedLayer.buffer) {
      console.log("❌ Cannot update embedded layer - missing components:", {
        hasLayer: !!embeddedLayer,
        hasInstance: !!embeddedLayer?.kidlispInstance,
        hasBuffer: !!embeddedLayer?.buffer
      });
      return false;
    }

    // Safety check: Validate API object has required methods
    if (!api || typeof api.page !== 'function' || !api.screen) {
      console.error(`❌ Invalid API object for embedded layer ${embeddedLayer.cacheId}:`, {
        hasApi: !!api,
        hasPageMethod: typeof api?.page === 'function',
        hasScreen: !!api?.screen
      });
      
      // Mark layer as failed to prevent infinite retry loops
      embeddedLayer.failed = true;
      embeddedLayer.failureCount = (embeddedLayer.failureCount || 0) + 1;
      
      if (embeddedLayer.failureCount >= 3) {
        console.warn(`⚠️ Disabling failed embedded layer ${embeddedLayer.cacheId} after ${embeddedLayer.failureCount} failures`);
        embeddedLayer.disabled = true;
      }
      
      return false;
    }

    // Check if layer has valid parsed code
    if (!embeddedLayer.parsedCode || embeddedLayer.parsedCode.length === 0) {
      console.warn(`⚠️ Empty parsed code for embedded layer ${embeddedLayer.cacheId}`);
      return false;
    }

    // Skip disabled layers
    if (embeddedLayer.disabled) {
      return false;
    }

    // Track if any drawing commands were executed
    let didRender = false;

    const originalPage = api?.screen
      ? {
          width: api.screen.width,
          height: api.screen.height,
          pixels: api.screen.pixels,
        }
      : null;

    try {
      // console.log(`🎯 Updating nested embedded layer: ${embeddedLayer.cacheId}`);

      // Switch to drawing on the embedded buffer using page()
      api.page(embeddedLayer.buffer);
      // console.log(`📄 Switched to nested buffer: ${embeddedLayer.cacheId}`);

      // Give embedded layer its own incrementing frame counter for smooth animations
      if (!embeddedLayer.localFrameCount) {
        embeddedLayer.localFrameCount = 0;
      }
      embeddedLayer.localFrameCount += 1;

      // CRITICAL: Each embedded layer needs its own independent timeline
      embeddedLayer.kidlispInstance.frameCount = embeddedLayer.localFrameCount;
      embeddedLayer.kidlispInstance.frameCounter = embeddedLayer.localFrameCount;
      
      // 🎨 Mark as embedded so wipe() becomes a no-op (embedded buffers should accumulate)
      embeddedLayer.kidlispInstance.isEmbeddedLayer = true;

      // Ensure timing state is preserved for the embedded instance
      if (!embeddedLayer.kidlispInstance.timingStates) {
        embeddedLayer.kidlispInstance.timingStates = new Map();
      }

      // ⚡ PERFORMANCE: Cache expensive API object creation for nested updates
      const nestedApiCacheKey = `nested_${embeddedLayer.cacheId}_${embeddedLayer.width}x${embeddedLayer.height}`;
      let embeddedApi = this.embeddedApiCache.get(nestedApiCacheKey);

      if (!embeddedApi) {
        // Create API context with proper frame, width, height and KidLisp commands
        const globalEnv = this.getGlobalEnv();

        embeddedApi = {
          ...globalEnv,
          ...api,
          system: api.system, // Ensure system context is available in embedded layers
          screen: {
            ...api.screen,
            width: embeddedLayer.width,
            height: embeddedLayer.height,
            pixels: embeddedLayer.buffer.pixels
          },
          // 🔧 CRITICAL: Include page function for nested embeds
          page: api.page,
          // Execute drawing commands directly to the embedded buffer and track rendering
          line: (...args) => {
            didRender = true;
            return api.line(...args);
          },
          ink: (...args) => {
            didRender = true;
            return api.ink(...args);
          },
          wipe: (...args) => {
            didRender = true;
            // Cache wipe result for embedded layers (avoids recomputing gradients every frame)
            // Skip caching for dynamic colors (rainbow, zebra) that change each frame.
            const argsStr = args.length > 0 ? JSON.stringify(args) : "";
            const hasDynamicColor = argsStr.includes('rainbow') || argsStr.includes('zebra');
            if (args.length > 0 && embeddedLayer.hasBeenEvaluated && !hasDynamicColor) {
              if (!embeddedLayer._wipeCache) embeddedLayer._wipeCache = {};
              const cache = embeddedLayer._wipeCache;
              if (cache.key === argsStr && cache.snapshot &&
                  cache.width === embeddedLayer.width && cache.height === embeddedLayer.height) {
                embeddedLayer.buffer.pixels.set(cache.snapshot);
                return;
              }
              api.wipe(...args);
              const px = embeddedLayer.buffer.pixels;
              if (px && px.length > 0) {
                cache.snapshot = new Uint8ClampedArray(px);
                cache.key = argsStr;
                cache.width = embeddedLayer.width;
                cache.height = embeddedLayer.height;
              }
              return;
            }
            api.wipe(...args);
          },
          circle: (...args) => {
            didRender = true;
            return api.circle(...args);
          },
          tri: (...args) => {
            didRender = true;
            return api.tri(...args);
          },
          box: (...args) => {
            didRender = true;
            return api.box(...args);
          },
          point: (...args) => {
            didRender = true;
            return api.point(...args);
          },
          poly: (...args) => {
            didRender = true;
            return api.poly(...args);
          },
          paste: (...args) => {
            didRender = true;
            return api.paste(...args);
          },
          stamp: (...args) => {
            didRender = true;
            return api.stamp(...args);
          },
          write: (...args) => {
            didRender = true;
            return api.write(...args);
          },
          flood: (...args) => {
            didRender = true;
            return api.flood(...args);
          },
          fade: (...args) => {
            didRender = true;
            return api.fade(...args);
          },
        };
        this.embeddedApiCache.set(nestedApiCacheKey, embeddedApi);
      }

      // Update frame-specific properties
      const frameValue = api.frame || this.frameCount || 0;
      const smoothFrameValue = embeddedLayer.localFrameCount;
      embeddedApi.frame = smoothFrameValue;
      embeddedApi.width = embeddedLayer.width;
      embeddedApi.height = embeddedLayer.height;
      embeddedApi.screen.width = embeddedLayer.width;
      embeddedApi.screen.height = embeddedLayer.height;
      embeddedApi.screen.pixels = embeddedLayer.buffer.pixels;

      // 🎨 First-word color: bake firstLineColor into the embedded buffer ONCE
      // (mirrors layer0 seeding in standalone). Calling api.wipe directly runs
      // the BIOS wipe so fade:/p0/p1/rainbow/zebra render as gradients at the
      // embedded dimensions. Resets when source/buffer changes.
      if (
        !embeddedLayer.firstLineColorApplied &&
        embeddedLayer.kidlispInstance.firstLineColor
      ) {
        try {
          api.wipe(embeddedLayer.kidlispInstance.firstLineColor);
        } catch (err) {
          console.warn(
            "⚠️ embedded first-line wipe failed:",
            err?.message,
          );
        }
        embeddedLayer.firstLineColorApplied = true;
      }

      // ⚡ PERFORMANCE: Optimize environment updates (avoid expensive spread)
      const localEnv = embeddedLayer.kidlispInstance.localEnv;
      localEnv.width = embeddedLayer.width;
      localEnv.height = embeddedLayer.height;
      localEnv.frame = smoothFrameValue;
      localEnv['width/2'] = embeddedLayer.width / 2;
      localEnv['height/2'] = embeddedLayer.height / 2;

      // Set up embedded environment (reuse localEnv to avoid spread operation)
      const modScrollValue = frameValue % (embeddedLayer.width + embeddedLayer.height);
      const embeddedEnv = localEnv; // Reuse instead of spreading
      embeddedEnv.scroll = modScrollValue;

      // Execute the KidLisp code (it will draw to the embedded buffer via page())
      // console.log(`🎮 Executing embedded layer: ${embeddedLayer.originalCacheId}`);
      // console.log(`📝 Source code: ${embeddedLayer.source || 'No source available'}`);

      // 🎬 CRITICAL: Reset the wipe flag before each frame evaluation
      // This allows animated embedded pieces to wipe and redraw each frame
      embeddedLayer.kidlispInstance.embeddedLayerWipedOnce = false;

      embeddedLayer.kidlispInstance.evaluate(
        embeddedLayer.parsedCode,
        embeddedApi,
        embeddedEnv
      );

      // Mark as evaluated this frame so the paint() forEach doesn't re-evaluate.
      embeddedLayer.hasBeenEvaluated = true;
      embeddedLayer.lastFrameEvaluated = frameValue;

      // console.log(`✅ Embedded layer execution complete: ${embeddedLayer.originalCacheId}`);

    } catch (error) {
      console.error(`❌ Error updating nested embedded layer ${embeddedLayer.cacheId}:`, error);
      
      // Mark layer as failed to prevent infinite retry loops
      embeddedLayer.failed = true;
      embeddedLayer.failureCount = (embeddedLayer.failureCount || 0) + 1;
      embeddedLayer.lastError = error.message;
      
      // Stop retrying after 3 failures
      if (embeddedLayer.failureCount >= 3) {
        console.warn(`⚠️ Disabling failed embedded layer ${embeddedLayer.cacheId} after ${embeddedLayer.failureCount} failures`);
        embeddedLayer.disabled = true;
      }
      
    } finally {
      if (originalPage && typeof api?.page === "function") {
        try {
          api.page(originalPage);
          if (api.screen) {
            api.screen.pixels = originalPage.pixels;
          }
        } catch (restoreError) {
          console.error("❌ Error switching back to original page:", restoreError);
        }
      }
    }
    // Return whether any drawing commands were executed
    return didRender;
  }

  // Manual pixel compositing for embedded layers (optimized)
  compositeEmbeddedLayer(api, embeddedLayer) {
    if (!api || !embeddedLayer?.buffer) {
      return;
    }

    const destinationPage = api.screen
      ? {
          width: api.screen.width,
          height: api.screen.height,
          pixels: api.screen.pixels,
        }
      : null;

    if (destinationPage && typeof api.page === "function") {
      api.page(destinationPage);
      api.screen.pixels = destinationPage.pixels;
    }

    const alpha = typeof embeddedLayer.alpha === "number" ? embeddedLayer.alpha : 255;
    
    // If alpha is used, request persistence to allow accumulation
    if (alpha < 255) {
      // console.log(`Requesting persistence due to alpha: ${alpha}`);
      this.preserveLayer0NextFrame = true;
    }

    // Force integer coordinates to avoid sub-pixel indexing issues
    const destX = Math.round(embeddedLayer.x || 0);
    const destY = Math.round(embeddedLayer.y || 0);

    if (destX === 0 && destY === 0 && alpha < 255) {
       // console.log(`Composite at 0,0 with alpha ${alpha}. Preserve: ${this.preserveLayer0NextFrame}`);
    }

    this.pasteWithAlpha(
      api,
      embeddedLayer.buffer,
      destX,
      destY,
      alpha,
    );
  }
}

// Singleton KidLisp instance to preserve state across inline and .lisp file executions
let globalKidLispInstance = null;

function ensureGlobalInstance() {
  if (!globalKidLispInstance) {
    globalKidLispInstance = new KidLisp();
  }
  return globalKidLispInstance;
}

// Module function that reuses a singleton KidLisp instance to preserve `once` state
function module(source, isLispFile = false) {
  return ensureGlobalInstance().module(source, isLispFile);
}

// Standalone parse function (for compatibility)
function parse(program) {
  const lisp = new KidLisp();
  return lisp.parse(program);
}

// 🎚️ Slide update function - calls slideUpdate on the global singleton instance
// This is the instance used by lisp.module() for loaded pieces
function slideUpdate(source) {
  if (globalKidLispInstance) {
    globalKidLispInstance.slideUpdate(source);
  } else {
    console.warn('🎚️ slideUpdate called but no global KidLisp instance exists');
  }
}

// 🎵 Update KidLisp audio globals - calls updateAudioGlobals on the global singleton instance
// This is used by the jukebox to send audio data to KidLisp pieces
function updateKidLispAudio(audioData) {
  if (globalKidLispInstance) {
    globalKidLispInstance.updateAudioGlobals(audioData);
  }
}

// Get the global KidLisp instance (for external access)
function getGlobalInstance() {
  return globalKidLispInstance;
}

// Standalone evaluate function (for compatibility with tests, and an empty api)
function evaluate(parsed, api = {}) {
  const lisp = new KidLisp();
  return lisp.evaluate(parsed, api);
}

function parseRGBString(text) {
  if (!isValidRGBString(text)) return null;
  
  const trimmed = text.trim();
  
  // Try space-separated first (RGB or RGBA)
  const spaceSeparated = trimmed.split(/\s+/);
  if ((spaceSeparated.length === 3 || spaceSeparated.length === 4) && spaceSeparated.every(isValidRGBComponent)) {
    return spaceSeparated.map(v => parseInt(v, 10));
  }
  
  // Try comma-separated (RGB or RGBA)
  const commaSeparated = trimmed.split(/,\s*/);
  if ((commaSeparated.length === 3 || commaSeparated.length === 4) && commaSeparated.every(isValidRGBComponent)) {
    return commaSeparated.map(v => parseInt(v, 10));
  }
  
  return null;
}

// Check if the prompt should use syntax highlighting (includes nopaint brushes)
// This is separate from isKidlispSource which determines execution mode
function shouldUseSyntaxHighlighting(promptText) {
  if (!promptText || typeof promptText !== "string") return false;
  
  const trimmed = promptText.trim();
  
  // Check if it's actual KidLisp code
  if (isKidlispSource(promptText)) {
    return true;
  }
  
  // Check for nopaint brush commands that should be highlighted but NOT executed as KidLisp
  const nopaintBrushes = [
    "box", "shape", "line", "rect", "fill", "smear", "spray", 
    "plot", "oval", "circle", "handprint", "word", "paste", "stamp"
  ];
  const firstWord = trimmed.split(/\s+/)[0].toLowerCase();
  if (nopaintBrushes.includes(firstWord)) {
    return true;
  }
  
  return false;
}

// Check if this is actual KidLisp code (not just nopaint with highlighting)
// Used for UI indicators like green cursor
function isActualKidLisp(promptText) {
  if (!promptText || typeof promptText !== "string") return false;
  return isKidlispSource(promptText);
}

// Check if the prompt is currently in kidlisp mode based on the input text
function isPromptInKidlispMode(promptText) {
  if (!promptText || typeof promptText !== "string") return false;
  // Use the highlighting function which includes both KidLisp and nopaint brushes
  return shouldUseSyntaxHighlighting(promptText);
}

// Add result logging to see if detection is working
function logKidlispDetection(source) {
  const result =
    source.includes("\n") || source.includes("wipe") || source.includes("line");
  if (VERBOSE) {
    console.log(
      "🔍 MANUAL DETECTION for:",
      JSON.stringify(source),
      "result:",
      result,
    );
  }
  return result;
}

// Utility function to check if a string matches the nanoid pattern used by store-kidlisp
// Uses customAlphabet('0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz', 4-12)
// Starts at 4 characters, grows incrementally to 12 as needed
// Must contain at least one digit AND one letter to distinguish from disk names
function isNanoidPattern(str) {
  if (!str || typeof str !== "string") return false;
  // Check for nanoid lengths from 4 to 12 characters (incremental growth)
  if (str.length < 4 || str.length > 12) return false;
  // Must contain only alphanumeric characters
  if (!/^[0-9A-Za-z]+$/.test(str)) return false;
  // Must contain at least one digit AND one letter to distinguish from disk names like "prompt"
  const hasDigit = /[0-9]/.test(str);
  const hasLetter = /[A-Za-z]/.test(str);
  return hasDigit && hasLetter;
}

// Function to fetch multiple cached KidLisp codes in a single request
async function fetchMultipleCachedCodes(codeArray, api = null) {
  if (!codeArray || codeArray.length === 0) {
    return {};
  }

  // Skip API calls in OBJKT mode (offline packages)
  const isObjktMode = checkPackMode();

  if (isObjktMode) {
    return {}; // Return empty results in OBJKT mode
  }

  console.log("🔧 fetchMultipleCachedCodes called with:", codeArray, "- attempting batch HTTPS fetch");

  // Use relative URL that works in both local and production
  const codesParam = encodeURIComponent(codeArray.join(','));
  const fullUrl = `/api/store-kidlisp?codes=${codesParam}`;
  console.log("🌐 Batch fetch URL:", fullUrl);

  try {
    console.log("🌐 About to fetch batch...");
    const response = await fetch(fullUrl);
    console.log("🌐 Batch fetch completed, response received");
    console.log("🌐 Response details:", {
      url: response.url,
      status: response.status,
      statusText: response.statusText,
      ok: response.ok
    });

    if (response.ok) {
      const data = await response.json();
      console.log(`✅ Successfully loaded batch of ${codeArray.length} codes`, data.summary);

      // Extract just the sources from the results
      const sources = {};
      Object.entries(data.results).forEach(([code, result]) => {
        if (result && result.source) {
          sources[code] = result.source;
          // Batch fetched source code debug log removed for performance
        } else {
          console.warn(`❌ No source found for code: ${code}`);
          sources[code] = null;
        }
      });

      return sources;
    } else {
      console.error(`❌ Failed to load batch of cached codes: HTTP ${response.status}: ${response.statusText}`);
      return {};
    }
  } catch (error) {
    console.error(`❌ Network error loading batch of cached codes`, error);
    return {};
  }
}

// Function to fetch cached KidLisp code from nanoid
async function fetchCachedCode(nanoidCode, api = null) {
  // Skip API calls in OBJKT mode (offline packages)
  const isObjktMode = checkPackMode();

  if (isObjktMode) {
    return null; // Return null in OBJKT mode
  }

  // Helper function to try fetching from a specific URL
  const tryFetch = async (url, isProduction = false) => {
    return new Promise(async (resolve) => {
      // Check if we're in Node.js environment
      if (typeof process !== 'undefined' && process.versions && process.versions.node) {
        // Import https module dynamically for Node.js environment
        const https = await import('https');
        const options = { rejectUnauthorized: false }; // Allow self-signed certificates

        https.get(url, options, (res) => {
          let data = '';

          res.on('data', (chunk) => {
            data += chunk;
          });

          res.on('end', () => {
            try {
              const parsed = JSON.parse(data);
              if (parsed && parsed.source) {
                // console.log(`✅ Successfully fetched KidLisp code: ${nanoidCode} from ${isProduction ? 'production' : 'local'} (${parsed.source.length} chars)`);
                resolve(parsed.source);
              } else {
                console.error(`❌ Failed to load cached code: ${nanoidCode} - No source in response from ${url}`, parsed);
                resolve(null);
              }
            } catch (err) {
              console.error(`❌ Failed to parse JSON for cached code: ${nanoidCode} from ${url}`, err, 'Raw response:', data);
              resolve(null);
            }
          });
        }).on('error', (err) => {
          console.error(`❌ Network error loading cached code: ${nanoidCode} from ${url}`, err);
          resolve(null);
        });
      } else {
        // Browser environment - fallback to fetch
        fetch(url).then(response => {
          if (response.ok) {
            return response.json().then(data => {
              if (data && data.source) {
                // console.log(`✅ Successfully fetched KidLisp code: ${nanoidCode} from ${isProduction ? 'production' : 'local'} (${data.source.length} chars)`);
                resolve(data.source);
              } else {
                console.error(`❌ Failed to load cached code: ${nanoidCode} - No source in response from ${url}`, data);
                resolve(null);
              }
            });
          } else {
            if (response.status !== 404) {
              console.error(`❌ Failed to load cached code: ${nanoidCode} - HTTP ${response.status}: ${response.statusText} from ${url}`);
            }
            resolve(null);
          }
        }).catch(error => {
          console.warn(`⚠️ Network error loading embedded piece $${nanoidCode}:`, error.message || error);
          resolve(null);
        });
      }
    });
  };

  // In spider mode, skip local server and go straight to production
  if (typeof window !== 'undefined' && window.acSPIDER) {
    const productionUrl = `https://aesthetic.computer/api/store-kidlisp?code=${nanoidCode}`;
    // console.log(`🕷️ Spider mode: fetching from production: ${productionUrl}`);
    const productionSource = await tryFetch(productionUrl, true);
    return productionSource;
  }

  // First try local dev server
  const localUrl = `/api/store-kidlisp?code=${nanoidCode}`;
  // console.log(`🔍 Attempting to fetch ${nanoidCode} from local dev server: ${localUrl}`);
  const localSource = await tryFetch(localUrl, false);
  
  if (localSource) {
    return localSource;
  }

  // Fallback to production aesthetic.computer domain
  const productionUrl = `https://aesthetic.computer/api/store-kidlisp?code=${nanoidCode}`;
  // Silent fallback — 404 on local just means it's not a kidlisp piece
  const productionSource = await tryFetch(productionUrl, true);
  
  return productionSource;
}

// Fetch full metadata for a KidLisp piece (including author handle, hits, etc.)
// Returns { source, handle, when, hits } or null
async function fetchKidlispMetadata(nanoidCode) {
  // Skip in OBJKT mode
  const isObjktMode = checkPackMode();
  if (isObjktMode) return null;

  const tryFetchMeta = async (url) => {
    try {
      const response = await fetch(url);
      if (response.ok) {
        const data = await response.json();
        if (data && data.source) {
          return {
            source: data.source,
            handle: data.handle || null,
            when: data.when || null,
            hits: data.hits || 0,
            kept: data.kept || null,
          };
        }
      }
    } catch (error) {
      console.error(`❌ Failed to fetch metadata: ${nanoidCode}`, error);
    }
    return null;
  };

  // Try local first, then production
  const localUrl = `/api/store-kidlisp?code=${nanoidCode}`;
  const localMeta = await tryFetchMeta(localUrl);
  if (localMeta) return localMeta;

  const productionUrl = `https://aesthetic.computer/api/store-kidlisp?code=${nanoidCode}`;
  return await tryFetchMeta(productionUrl);
}

// Export function to get syntax highlighting colors for progress bars
function getSyntaxHighlightingColors(source) {
  if (!source) {
    return [{ type: "default", r: 220, g: 60, b: 60, weight: 1.0 }];
  }

  // Use existing tokenizer
  const tokens = tokenize(source);
  if (tokens.length === 0) {
    return [{ type: "default", r: 220, g: 60, b: 60, weight: 1.0 }];
  }

  // Create a temporary KidLisp instance to access color methods
  const tempInstance = new KidLisp();
  tempInstance.isEditMode = true; // Enable edit mode to prevent transparent text

  // Map tokens to colors using existing syntax highlighting system
  const colors = tokens.map(token => {
    const weight = Math.max(0.01, token.length / source.length);
    const colorStr = tempInstance.getTokenColor(token, tokens, tokens.indexOf(token));

    // Convert color string to RGB values
    let r, g, b;

    // Handle RGB format colors (like "192,192,192")
    if (colorStr.includes(',')) {
      const parts = colorStr.split(',').map(p => parseInt(p.trim()));
      r = parts[0] || 220;
      g = parts[1] || 60;
      b = parts[2] || 60;
    } else {
      // Handle named colors
      switch (colorStr) {
        case "cyan":
        case "teal":
          r = 64; g = 224; b = 208;
          break;
        case "lime":
          r = 50; g = 205; b = 50;
          break;
        case "green":
          r = 34; g = 139; b = 34;
          break;
        case "yellow":
          r = 255; g = 255; b = 0;
          break;
        case "orange":
          r = 255; g = 165; b = 0;
          break;
        case "purple":
          r = 128; g = 0; b = 128;
          break;
        case "magenta":
          r = 255; g = 0; b = 255;
          break;
        case "red":
          r = 255; g = 0; b = 0;
          break;
        case "gray":
        case "grey":
          r = 128; g = 128; b = 128;
          break;
        case "white":
          r = 255; g = 255; b = 255;
          break;
        default:
          r = 220; g = 80; b = 80; // Fallback red
      }
    }

    // Classify token type for semantic information
    let type = "default";
    if (token === "(" || token === ")" || token === ",") {
      type = "punctuation";
    } else if (/^-?\d+(\.\d+)?$/.test(token)) {
      type = "number";
    } else if (token.startsWith('"') && token.endsWith('"')) {
      type = "string";
    } else if (token.startsWith(";")) {
      type = "comment";
    } else if (["+", "-", "*", "/", "%", "mod", "=", ">", "<", ">=", "<=", "abs", "sqrt", "min", "max"].includes(token)) {
      type = "operator";
    } else if (["def", "if", "cond", "later", "once", "lambda", "let", "do", "repeat"].includes(token)) {
      type = "special";
    } else {
      type = "function";
    }

    return { type, r, g, b, weight, token };
  });

  return colors;
}


export {
  loopDeadline,
  ensureGlobalInstance,
  module,
  parse,
  evaluate,
  slideUpdate,
  updateKidLispAudio,
  getGlobalInstance,
  KidLisp,
  isKidlispSource,
  isValidRGBString,
  encodeKidlispForUrl,
  decodeKidlispFromUrl,
  isPromptInKidlispMode,
  isActualKidLisp,
  fetchCachedCode,
  fetchMultipleCachedCodes,
  fetchKidlispMetadata,
  getCachedCode,
  setCachedCode,
  getSyntaxHighlightingColors,
  tokenize,
  initPersistentCache,
  getCachedCodeMultiLevel,
  clearAllCaches,
  saveCodeToAllCaches,
  globalCodeCache,
  enableKidlispConsole,
  isKidlispConsoleEnabled,
  postKidlispConsoleImage,
  // Execution trace system
  enableKidlispTrace,
  disableKidlispTrace,
  isKidlispTraceEnabled,
  clearExecutionTrace,
  getExecutionTrace,
  postExecutionTrace,
};
