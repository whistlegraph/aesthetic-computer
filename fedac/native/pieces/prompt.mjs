// prompt.mjs — Native command-line piece for fedac
// Text input at top-left, pink block cursor, no prompt prefix.
// Anything typed (except "notepat") is evaluated as KidLisp source.

let input = "";
let cursor = 0; // cursor position within input
let cursorVisible = true;
let cursorFrame = 0;
let history = [];
let historyIndex = -1;
let message = "";
let messageFrame = 0;
let shiftHeld = false;
let frame = 0;
let voiceOff = false; // true when user sets voice to "off"
let T = __theme.update(); // global theme (auto dark/light)
let tabMatches = []; // current tab completion candidates
let tabIndex = -1;   // cycling index for tab
let tabPrefix = "";   // what was typed before tab

// Discovered piece names (populated in boot via system.listPieces)
let PIECE_NAMES = [];
// Built-in non-piece commands
const BUILTIN_COMMANDS = [
  "version", "reboot", "off", "clear", "help", "ssh", "hi", "bye", "ls", "papers", "link", "login", "midi", "mono",
];
// All completable commands (built in boot)
let COMMANDS = [];
const WHISTLEGRAPH_COMMANDS_URL = "https://whistlegraph.org/api/commands";
const WHISTLEGRAPH_COMMANDS = new Map();
let whistlegraphFetchStarted = false;
let whistlegraphFetchConsumed = false;

// Sketch on miss: a plain word or two that isn't KidLisp becomes a drawing.
// aesthetic.computer/api/sketch answers {code, source} (a stored KidLisp
// sketch of the word), {near} (a typo of a real piece) or {skip}. A fresh
// drawing streams instead (stream=1): its code as plain text, then a
// \u0000 line carrying that JSON, so the code shows up as it's written.
const SKETCH_URL = "https://aesthetic.computer/api/sketch?stream=1&word=";
let sketchPending = null; // { word, cmd } while its fetch is in flight
let lastWifi = null;      // the API's wifi object, for wifi.connected

// 1–3 lowercase words the server accepts, none of them KidLisp vocabulary
// (so "red" or "wipe blue" still run as KidLisp).
function sketchable(text) {
  if (!/^[a-z][a-z' -]{1,30}$/.test(text)) return false;
  const words = text.trim().split(/\s+/);
  if (words.length > 3) return false;
  const vocab = globalThis.KidLispModule?.KIDLISP_VOCABULARY;
  return !(vocab && words.some((w) => vocab.has(w)));
}
// $code aliases
const CODE_NAMES = ["$roz"];
// Piece descriptions (for tab completion display)
const PIECE_DESC = {
  "notepat":       "synthesizer instrument",
  "cap":           "camera video recorder",
  "catnom":        "category muncher game",
  "os":            "system update (OTA)",
  "wifi":          "network picker",
  "claude":        "AI assistant",
  "aesel":         "make a piece or edit a Rax model",
  "rax":           "view the live Rax room",
  "terminal":      "PTY terminal",
  "geo":           "geolocation",
  "chat":          "real-time chat",
  "laer-klokken":  "clock room chat",
  "machine":       "hardware info",
  "roz":           "generative art",
  "list":          "all commands",
  "ls":            "→ list",
  "papers":        "papers site",
  "clock":         "melody clock",
  "brick-breaker": "paddle + ball game",
  "gostop":        "go/stop rhythm",
  "beat":          "percussion",
  "shh":           "noise drone",
  "dync":          "percussive pad",
  "chart":         "diagram sketch",
  "f3ral3xp":      "feral expression",
  "3x3":           "ortholinear pad",
  "print":         "printer / thermal",
  "theme":         "prompt theme",
  "voice":         "system voice",
  "link":          "pair this device with an account",
  "login":         "→ link",
  "raylibtest":    "raylib software renderer test",
  "midi":          "usb midi + udp relay",
  "dark":          "dark mode",
  "light":         "light mode",
  "auto":          "auto dark/light",
  "error":         "error screen",
  "404":           "not found",
};

function installWhistlegraphCommands(data) {
  const entries = Array.isArray(data) ? data : data?.commands || [];
  if (!entries.length) return false;
  WHISTLEGRAPH_COMMANDS.clear();
  for (const entry of entries) {
    if (!entry?.code) continue;
    const code = String(entry.code).toLowerCase();
    const command = entry.command || (entry.bare ? code : "wg " + code);
    WHISTLEGRAPH_COMMANDS.set(code, entry);
    PIECE_DESC[command] = (entry.title || "Whistlegraph") + " — whistlegraph";
  }
  COMMANDS = [...new Set([
    ...PIECE_NAMES,
    ...BUILTIN_COMMANDS,
    ...CODE_NAMES,
    ...[...WHISTLEGRAPH_COMMANDS.values()].map((entry) => entry.command),
  ])].sort();
  return true;
}

function whistlegraphFromInput(input) {
  const value = String(input || "").trim().toLowerCase();
  const explicit = value.match(/^wg(?:\s+|:)([a-z0-9]+)$/);
  if (explicit) return WHISTLEGRAPH_COMMANDS.get(explicit[1]) || null;
  const entry = WHISTLEGRAPH_COMMANDS.get(value);
  return entry?.bare ? entry : null;
}

const SHIFT_MAP = {
  "1":"!", "2":"@", "3":"#", "4":"$", "5":"%",
  "6":"^", "7":"&", "8":"*", "9":"(", "0":")",
  "-":"_", "=":"+", "[":"{", "]":"}", "\\":"|",
  ";":":", "'":'"', ",":"<", ".":">", "/":"?", "`":"~",
};

// KidLisp syntax highlighting colors
const KL_KEYWORDS = new Set([
  "ink","line","circle","box","wipe","fade","write","grid","plot",
  "spin","zoom","scroll","contrast","noise","blend","mirror",
  "w","h","w/2","h/2","t","frame","pi","tau",
  "sin","cos","tan","abs","sqrt","floor","ceil","round","min","max","pow","mod",
  "?","...",
]);
const KL_COLORS = new Set([
  "red","green","blue","cyan","magenta","yellow","white","black",
  "orange","pink","purple","gray","grey","rainbow",
]);

function klTokenColor(token) {
  if (KL_COLORS.has(token)) return [255, 140, 100]; // warm orange for color names
  if (KL_KEYWORDS.has(token)) return [120, 180, 255]; // blue for keywords
  if (/^-?\d+(\.\d+)?$/.test(token)) return [180, 220, 140]; // green for numbers
  if (/^[a-z]/.test(token) && token.includes("/")) return [180, 220, 140]; // w/2 etc
  return null; // default
}

// Built-in $code aliases
const CODES = {
  "$roz": `fade:red-blue-black-blue-red
ink (? rainbow white 0) (1s... 24 64)
line w/2 0 w/2 h
(spin (2s... -1.125 1.125)) (zoom 1.1)
(0.5s (contrast 1.05))
(scroll (? -0.1 0 0.1) (? -0.1 0 0.1))
ink (? cyan yellow magenta) 8
circle w/2 h/2 (? 2 4 8)`,
};

function readUsbMidiStatus(system) {
  try {
    return system?.usbMidi?.status?.() || system?.usbMidi || null;
  } catch (_) {
    return system?.usbMidi || null;
  }
}

function formatUsbMidiStatus(status) {
  if (!status) return "usb midi unavailable";
  if (status.active) {
    let msg = "usb midi active";
    if (status.alsaDevice) msg += " " + status.alsaDevice;
    else if (status.udc) msg += " " + status.udc;
    if (status.port) msg += " via " + status.port;
    return msg;
  }
  if (status.enabled) {
    return status.reason && status.reason !== "ok"
      ? "usb midi enabled (" + status.reason + ")"
      : "usb midi enabled";
  }
  if (status.reason && status.reason !== "disabled" && status.reason !== "uninitialized") {
    return "usb midi off (" + status.reason + ")";
  }
  return "usb midi off";
}

function readConfig(system) {
  try {
    const raw = system?.readFile?.("/mnt/config.json");
    return raw ? JSON.parse(raw) : {};
  } catch (_) {
    return {};
  }
}

function udpMidiRelayEnabled(system) {
  const cfg = readConfig(system);
  return cfg.udpMidiBroadcast === true || cfg.udpMidiBroadcast === "true";
}

function formatUdpMidiRelayStatus(system) {
  const cfg = readConfig(system);
  const enabled = cfg.udpMidiBroadcast === true || cfg.udpMidiBroadcast === "true";
  if (!enabled) return "udp midi relay off";
  if (cfg.handle) return "udp midi relay on @" + cfg.handle;
  return "udp midi relay on";
}

function boot({ system }) {
  message = "";
  // Load saved theme from config (persists across reboots)
  try {
    const raw = system?.readFile?.("/mnt/config.json");
    if (raw) {
      const cfg = JSON.parse(raw);
      if (cfg.theme) __theme.apply(cfg.theme);
      if (cfg.darkMode === "dark") __theme._forceDark = true;
      else if (cfg.darkMode === "light") __theme._forceDark = false;
      if (cfg.darkMode) { __theme._lastCheck = 0; __theme.update(); }
      voiceOff = cfg.voice === "off";
    }
  } catch (_) {}
  // Discover all available pieces dynamically.
  // listPieces returns .lisp files with the extension intact (so list.mjs can
  // bucket them); for prompt dispatch we want bare command names.
  PIECE_NAMES = (system?.listPieces?.() || [])
    .map(n => (n.endsWith && n.endsWith(".lisp")) ? n.slice(0, -5) : n)
    .filter(n => n !== "prompt" && n !== "lisp" && n !== "cc");
  PIECE_NAMES.sort();
  COMMANDS = [...PIECE_NAMES, ...BUILTIN_COMMANDS, ...CODE_NAMES];
  whistlegraphFetchStarted = false;
  whistlegraphFetchConsumed = false;
  if (system?.fetch && !system.fetchPending) {
    system.fetch(WHISTLEGRAPH_COMMANDS_URL);
    whistlegraphFetchStarted = true;
  }
  // Restore input from KidLisp return (backspace/escape preserves source)
  if (globalThis.__promptRestore) {
    input = globalThis.__promptRestore;
    cursor = input.length;
    globalThis.__promptRestore = undefined;
  }
  // Outside-in remote prompt: ac-native stages text + commandId here when a
  // viewer publishes cmd:"prompt" or cmd:"prompt-bg" through /machines.
  //   prompt    — run execute() and let any jump it triggers stand
  //   prompt-bg — run execute() with jump intercepted, then bounce back to
  //               whatever piece the user had open (so notepat etc. survive)
  const remote = system?.consumePromptCmd?.();
  if (remote && remote.text) {
    const before = message;
    message = "";
    let ok = 1;
    let interceptedJump = null;

    if (remote.bg && system) {
      const origJump = system.jump;
      system.jump = (target) => { interceptedJump = target; };
      try {
        execute(remote.text, system);
      } catch (err) {
        ok = 0;
        message = "error: " + (err?.message || String(err));
      }
      system.jump = origJump;
    } else {
      try {
        execute(remote.text, system);
      } catch (err) {
        ok = 0;
        message = "error: " + (err?.message || String(err));
      }
    }

    let reply = message;
    if (!reply && interceptedJump) reply = "(suppressed jump → " + interceptedJump + ")";
    if (!reply) reply = "(no output)";
    try { system?.machinesResponse?.(remote.id, reply, ok); } catch (_) {}

    if (remote.bg) {
      // Bounce back to the user's prior piece without disrupting it.
      const returnTo = remote.returnTo || "prompt";
      if (returnTo && returnTo !== "prompt") {
        try { system?.jump?.(returnTo); } catch (_) {}
      }
      // Don't leak our captured message onto the prompt screen — though we
      // probably won't render it anyway since we're jumping away.
      message = before;
    } else if (!message) {
      // Restore prior message so the local screen doesn't get hijacked when
      // execute() didn't produce visible feedback.
      message = before;
    }
  }
}

function act({ event: e, system, sound, wifi }) {
  if (wifi) lastWifi = wifi;
  if (e.is("keyboard:down:shift")) { shiftHeld = true; return; }
  if (e.is("keyboard:up:shift")) { shiftHeld = false; return; }

  if (e.is("keyboard:down")) {
    const key = e.key;
    cursorFrame = 0;
    cursorVisible = true;

    // Keystroke voicing (JS fallback — C input loop also fires for zero-latency)
    if (!voiceOff) {
      if (key.length === 1) {
        sound?.speakCached?.(shiftHeld ? (SHIFT_MAP[key] ?? key.toUpperCase()) : key);
      } else if (key === "space") {
        sound?.speakCached?.("space");
      } else if (key === "backspace") {
        sound?.speakCached?.("back");
      } else if (key === "enter" || key === "return") {
        sound?.speakCached?.("enter");
      } else if (key === "escape") {
        sound?.speakCached?.("clear");
      } else if (key === "tab") {
        sound?.speakCached?.("tab");
      }
    }

    if (key === "tab") {
      // Tab completion
      const prefix = input.slice(0, cursor).toLowerCase();
      if (prefix.length > 0) {
        if (tabPrefix !== prefix) {
          // New prefix — build match list
          tabPrefix = prefix;
          tabMatches = COMMANDS.filter(c => c.startsWith(prefix) && c !== prefix);
          tabIndex = -1;
        }
        if (tabMatches.length > 0) {
          tabIndex = (tabIndex + 1) % tabMatches.length;
          const match = tabMatches[tabIndex];
          input = match + input.slice(cursor);
          cursor = match.length;
        }
      }
      return;
    }
    // Any non-tab key resets tab state
    tabPrefix = "";
    tabMatches = [];
    tabIndex = -1;

    if (key === "enter" || key === "return") {
      const cmd = input.trim();
      if (cmd.length > 0) {
        history.unshift(cmd);
        historyIndex = -1;
        execute(cmd, system);
        input = "";
        cursor = 0;
      }
    } else if (key === "backspace") {
      if (cursor > 0) {
        input = input.slice(0, cursor - 1) + input.slice(cursor);
        cursor--;
      }
    } else if (key === "delete") {
      if (cursor < input.length) {
        input = input.slice(0, cursor) + input.slice(cursor + 1);
      }
    } else if (key === "escape") {
      input = "";
      cursor = 0;
    } else if (key === "arrowleft") {
      if (cursor > 0) cursor--;
    } else if (key === "arrowright") {
      if (cursor < input.length) cursor++;
    } else if (key === "home") {
      cursor = 0;
    } else if (key === "end") {
      cursor = input.length;
    } else if (key === "arrowup") {
      if (history.length > 0 && historyIndex < history.length - 1) {
        historyIndex++;
        input = history[historyIndex];
        cursor = input.length;
      }
    } else if (key === "arrowdown") {
      if (historyIndex > 0) {
        historyIndex--;
        input = history[historyIndex];
        cursor = input.length;
      } else if (historyIndex === 0) {
        historyIndex = -1;
        input = "";
        cursor = 0;
      }
    } else if (key === "space") {
      input = input.slice(0, cursor) + " " + input.slice(cursor);
      cursor++;
    } else if (key.length === 1) {
      const ch = shiftHeld ? (SHIFT_MAP[key] ?? key.toUpperCase()) : key;
      input = input.slice(0, cursor) + ch + input.slice(cursor);
      cursor++;
    }
  }
}

function execute(cmd, system) {
  const lower = cmd.toLowerCase();
  // Handle colon params: "clock:cdefg" → piece="clock", rest passed via jump
  const colonIdx = lower.indexOf(":");
  const baseName = colonIdx >= 0 ? lower.slice(0, colonIdx) : lower;
  // Also handle space params: "clock cdefg" → piece="clock"
  const spaceIdx = lower.indexOf(" ");
  const baseWord = spaceIdx >= 0 ? lower.slice(0, spaceIdx) : lower;

  // Built-in commands (non-piece)
  if (lower === "version") {
    message = system?.version || "unknown";
    messageFrame = 0;
    return;
  }
  if (lower === "reboot") {
    system?.reboot?.();
    return;
  }
  if (lower === "off" || lower === "shutdown" || lower === "poweroff") {
    message = "shutting down...";
    messageFrame = 0;
    system?.poweroff?.();
    return;
  }
  if (baseWord === "link" || baseWord === "login") {
    const code = cmd.slice(spaceIdx > 0 ? spaceIdx + 1 : cmd.length).trim();
    message = "~> link";
    messageFrame = 0;
    system?.jump?.(code ? "link:" + code : "link");
    return;
  }
  if (lower === "clear") {
    history = [];
    message = "";
    return;
  }
  if (lower === "help") {
    message = "type a piece name or kidlisp — tab to complete";
    messageFrame = 0;
    return;
  }
  if (baseWord === "mono") {
    // `mono` toggles, `mono on` / `mono off` set. Folds the output to one
    // centred signal (same as Menu Band's Mono box) and persists across boots.
    const arg = spaceIdx >= 0 ? lower.slice(spaceIdx + 1).trim() : "";
    const on = arg === "on" ? true : arg === "off" ? false : !system?.mono;
    system?.setMono?.(on);
    system?.saveConfig?.("mono", on ? "true" : "false");
    message = on ? "mono — output folded to one signal" : "stereo";
    messageFrame = 0;
    return;
  }
  if (lower === "ssh") {
    if (system?.sshStarted) {
      message = "ssh running on port 22";
    } else {
      system?.startSSH?.();
      message = "starting ssh...";
    }
    messageFrame = 0;
    return;
  }
  if (baseWord === "midi") {
    const arg = spaceIdx >= 0 ? lower.slice(spaceIdx + 1).trim() : "status";
    if (arg === "relay" || arg.startsWith("relay ")) {
      const relayArg = arg === "relay" ? "status" : arg.slice("relay ".length).trim();
      if (!relayArg || relayArg === "status") {
        message = formatUdpMidiRelayStatus(system);
        messageFrame = 0;
        return;
      }
      if (relayArg === "on" || relayArg === "enable") {
        system?.saveConfig?.("udpMidiBroadcast", "true");
        message = formatUdpMidiRelayStatus(system);
        messageFrame = 0;
        return;
      }
      if (relayArg === "off" || relayArg === "disable") {
        system?.saveConfig?.("udpMidiBroadcast", "false");
        message = formatUdpMidiRelayStatus(system);
        messageFrame = 0;
        return;
      }
      message = "usage: midi relay [status|on|off]";
      messageFrame = 0;
      return;
    }
    if (!arg || arg === "status") {
      message = formatUsbMidiStatus(readUsbMidiStatus(system)) + " | " + formatUdpMidiRelayStatus(system);
      messageFrame = 0;
      return;
    }
    if (arg === "on" || arg === "enable") {
      system?.saveConfig?.("usbMidi", "true");
      const status = system?.usbMidi?.enable?.() || readUsbMidiStatus(system);
      message = formatUsbMidiStatus(status);
      messageFrame = 0;
      return;
    }
    if (arg === "off" || arg === "disable") {
      system?.saveConfig?.("usbMidi", "false");
      const status = system?.usbMidi?.disable?.() || readUsbMidiStatus(system);
      message = formatUsbMidiStatus(status);
      messageFrame = 0;
      return;
    }
    if (arg === "refresh" || arg === "retry") {
      const status = system?.usbMidi?.refresh?.() || readUsbMidiStatus(system);
      message = formatUsbMidiStatus(status);
      messageFrame = 0;
      return;
    }
    message = "usage: midi [status|on|off|refresh|relay]";
    messageFrame = 0;
    return;
  }
  if (lower === "hi") {
    const raw = system?.readFile?.("/mnt/config.json");
    if (raw) {
      try {
        const cfg = JSON.parse(raw);
        if (cfg.handle) {
          message = "logged in as @" + cfg.handle;
        } else if (cfg.email) {
          message = "logged in as " + cfg.email;
        } else {
          message = "config exists but no user";
        }
      } catch (_) { message = "config parse error"; }
    } else {
      message = "not logged in — flash from an authenticated CLI";
    }
    messageFrame = 0;
    return;
  }
  if (lower === "bye") {
    const raw = system?.readFile?.("/mnt/config.json");
    let cfg = {};
    if (raw) try { cfg = JSON.parse(raw); } catch (_) {}
    const had = cfg.handle || cfg.email;
    delete cfg.handle;
    delete cfg.email;
    delete cfg.sub;
    system?.writeFile?.("/mnt/config.json", JSON.stringify(cfg, null, 2));
    message = had ? "logged out (was @" + had + ")" : "already logged out";
    messageFrame = 0;
    return;
  }

  // Set default boot piece
  if (baseWord === "boot") {
    if (spaceIdx > 0) {
      const pieceName = cmd.slice(spaceIdx + 1).trim();
      if (pieceName) {
        system?.saveConfig?.("piece", pieceName);
        message = "boot → " + pieceName;
      } else {
        message = "usage: boot <piece-name>";
      }
    } else {
      // Show current boot piece
      const raw = system?.readFile?.("/mnt/config.json");
      let cur = "notepat";
      if (raw) try { cur = JSON.parse(raw).piece || cur; } catch (_) {}
      message = "boot piece: " + cur;
    }
    messageFrame = 0;
    return;
  }

  // Dark/light mode override
  if (lower === "dark") {
    __theme._forceDark = true;
    __theme._lastCheck = 0;
    __theme.update();
    system?.saveConfig?.("darkMode", "dark");
    message = "dark mode";
    messageFrame = 0;
    return;
  }
  if (lower === "light") {
    __theme._forceDark = false;
    __theme._lastCheck = 0;
    __theme.update();
    system?.saveConfig?.("darkMode", "light");
    message = "light mode";
    messageFrame = 0;
    return;
  }
  if (lower === "auto") {
    __theme._forceDark = undefined;
    __theme._lastCheck = 0;
    __theme.update();
    system?.saveConfig?.("darkMode", "auto");
    message = "auto dark/light (LA time)";
    messageFrame = 0;
    return;
  }

  // Check for built-in $code aliases
  if (CODES[lower]) {
    message = "~> " + lower;
    messageFrame = 0;
    globalThis.__kidlispSource = CODES[lower];
    globalThis.__kidlispLabel = lower;
    system?.jump?.("lisp");
    return;
  }

  // "claude TOKEN" — associate Claude Code OAuth token with your handle
  if (baseWord === "claude" && spaceIdx > 0) {
    const token = cmd.slice(spaceIdx + 1).trim();
    if (token.startsWith("sk-ant-")) {
      message = "saving token...";
      messageFrame = 0;
      // Read handle from config
      let handle = "";
      let acToken = "";
      try {
        const raw = system?.readFile?.("/mnt/config.json");
        if (raw) {
          const cfg = JSON.parse(raw);
          handle = cfg.handle || "";
          acToken = cfg.token || "";
        }
      } catch (_) {}
      if (!handle) {
        message = "not logged in — flash from authenticated CLI first";
        messageFrame = 0;
        return;
      }
      // POST to API
      const url = "https://aesthetic.computer/.netlify/functions/claude-token";
      const body = JSON.stringify({ token });
      const headers = JSON.stringify({ "Content-Type": "application/json", "Authorization": "Bearer " + acToken });
      system?.fetchPost?.(url, body, headers);
      // Also save locally for immediate use
      system?.writeFile?.("/claude-token", token);
      message = "token saved for @" + handle;
      messageFrame = 0;
      return;
    }
  }

  // "git TOKEN" — associate GitHub PAT with your handle
  if (baseWord === "git" && spaceIdx > 0) {
    const pat = cmd.slice(spaceIdx + 1).trim();
    if (pat.startsWith("ghp_")) {
      message = "saving github token...";
      messageFrame = 0;
      let handle = "";
      let acToken = "";
      try {
        const raw = system?.readFile?.("/mnt/config.json");
        if (raw) {
          const cfg = JSON.parse(raw);
          handle = cfg.handle || "";
          acToken = cfg.token || "";
        }
      } catch (_) {}
      if (!handle) {
        message = "not logged in — flash from authenticated CLI first";
        messageFrame = 0;
        return;
      }
      const url = "https://aesthetic.computer/.netlify/functions/claude-token";
      const body = JSON.stringify({ githubPat: pat });
      const headers = JSON.stringify({ "Content-Type": "application/json", "Authorization": "Bearer " + acToken });
      system?.fetchPost?.(url, body, headers);
      system?.writeFile?.("/github-pat", pat);
      message = "github token saved for @" + handle;
      messageFrame = 0;
      return;
    }
  }

  // "papers" opens papers.aesthetic.computer
  if (lower === "papers") {
    message = "~> papers.aesthetic.computer";
    messageFrame = 0;
    // Native can't open a browser — show the URL as a message
    return;
  }

  // "ls" is an alias for "list"
  if (baseName === "ls" || baseWord === "ls") {
    message = "~> list";
    messageFrame = 0;
    system?.jump?.("list");
    return;
  }

  // "code" is an alias for "claude" piece
  if (baseName === "code" || baseWord === "code") {
    message = "~> code";
    messageFrame = 0;
    system?.jump?.("claude");
    return;
  }

  const whistlegraph = whistlegraphFromInput(lower);
  if (whistlegraph) {
    const url = whistlegraph.url || "https://whistlegraph.org/" + whistlegraph.code;
    message = "~> " + url;
    messageFrame = 0;
    system?.openBrowser?.(url);
    return;
  }

  // Dynamic piece jump — check if the command matches any discovered piece
  if (PIECE_NAMES.includes(baseName) || PIECE_NAMES.includes(baseWord)) {
    const pieceName = PIECE_NAMES.includes(baseName) ? baseName : baseWord;
    message = "~> " + pieceName;
    messageFrame = 0;
    // Native ac-native jump() only parses colon-separated params (see
    // jump_target/jump_params split in ac-native.c). Convert any space-
    // separated form "clock ceg dfa" into "clock:ceg:dfa" so the piece
    // receives params=["ceg","dfa"] instead of loading "/pieces/clock ceg dfa.mjs".
    // Commands that already use colons (e.g. "mo:1:c:e:g") pass through unchanged.
    let jumpArg = cmd;
    if (cmd.indexOf(":") < 0 && cmd.indexOf(" ") >= 0) {
      jumpArg = cmd.replace(/\s+/g, ":");
    }
    system?.jump?.(jumpArg);
    return;
  }

  // A plain word that isn't KidLisp: ask for a sketch of it while online.
  if (sketchable(lower) && lastWifi?.connected && system?.fetch && !system.fetchPending) {
    system.fetch(SKETCH_URL + encodeURIComponent(lower), { stream: true });
    sketchPending = { word: lower, cmd };
    message = "sketching " + lower + "...";
    messageFrame = 0;
    return;
  }

  // Everything else → KidLisp evaluator
  message = "~> lisp";
  messageFrame = 0;
  globalThis.__kidlispSource = cmd;
  globalThis.__kidlispLabel = cmd;
  system?.jump?.("lisp");
}

// Draw syntax-highlighted KidLisp text
function drawHighlighted(text, x0, y0, charW, ink, write, font) {
  // Tokenize by spaces and parens, preserving positions
  let cx = x0;
  let i = 0;
  while (i < text.length) {
    // Skip whitespace
    if (text[i] === " ") {
      cx += charW;
      i++;
      continue;
    }
    // Parens get special color
    if (text[i] === "(" || text[i] === ")") {
      ink(180, 120, 200); // purple parens
      write(text[i], { x: cx, y: y0, size: 1, font });
      cx += charW;
      i++;
      continue;
    }
    // Colon (fade separator)
    if (text[i] === ":") {
      ink(140, 140, 160);
      write(":", { x: cx, y: y0, size: 1, font });
      cx += charW;
      i++;
      continue;
    }
    // Collect token
    let token = "";
    const start = i;
    while (i < text.length && text[i] !== " " && text[i] !== "(" && text[i] !== ")") {
      token += text[i];
      i++;
    }
    const color = klTokenColor(token.toLowerCase());
    if (color) {
      ink(color[0], color[1], color[2]);
    } else {
      ink(T.fg, T.fg, T.fg + 10); // default text
    }
    write(token, { x: cx, y: y0, size: 1, font });
    cx += token.length * charW;
  }
}

function paint({ wipe, ink, box, write, screen, paintCount, system }) {
  collectFetches(system);
  frame++;
  const T = __theme.update();
  wipe(T.bg[0], T.bg[1], T.bg[2]);

  const W = screen.width;
  const H = screen.height;

  const charW = 8; // GNU Unifont's native 8x16 cells
  const charH = 16;
  const lineH = 18;
  const x0 = 4;
  const y0 = 4;
  const font = "unifont";

  // Cursor blink
  cursorFrame++;
  if (cursorFrame % 30 === 0) cursorVisible = !cursorVisible;

  // Input text with syntax highlighting
  drawHighlighted(input, x0, y0, charW, ink, write, font);

  // Pure block cursor
  if (cursorVisible) {
    const cx = x0 + cursor * charW;
    ink(T.cursor[0], T.cursor[1], T.cursor[2]);
    box(cx, y0, charW, charH, true);
    // Draw character under cursor if not at end
    if (cursor < input.length) {
      ink(T.dark ? 255 : 255, T.dark ? 255 : 255, T.dark ? 255 : 255);
      write(input[cursor], { x: cx, y: y0, size: 1, font });
    }
  }

  // Ghosted tab completion suggestions below input (with descriptions)
  let completionH = 0;
  {
    const prefix = input.slice(0, cursor).toLowerCase();
    if (prefix.length > 0) {
      const matches = COMMANDS.filter(c => c.startsWith(prefix) && c !== prefix);
      if (matches.length > 0) {
        const sugY = y0 + lineH + 1;
        for (let mi = 0; mi < Math.min(matches.length, 8); mi++) {
          const m = matches[mi];
          const sy = sugY + mi * (charH + 1);
          // Ghosted: dim text, highlight the matching prefix portion
          ink(T.fgDim, T.fgDim - 20, T.fgDim + 20);
          write(m.slice(0, prefix.length), { x: x0, y: sy, size: 1, font });
          ink(T.fgMute, T.fgMute - 10, T.fgMute + 10);
          write(m.slice(prefix.length), { x: x0 + prefix.length * charW, y: sy, size: 1, font });
          // Show description after the name
          const desc = PIECE_DESC[m];
          if (desc) {
            ink(T.fgMute - 20, T.fgMute - 20, T.fgMute - 10);
            write(" " + desc, { x: x0 + m.length * charW, y: sy, size: 1, font });
          }
          // Highlight current tab selection
          if (tabMatches.length > 0 && tabIndex >= 0 && matches[mi] === tabMatches[tabIndex]) {
            const fullLen = desc ? m.length + 1 + desc.length : m.length;
            ink(T.accent[0], T.accent[1], T.accent[2], 40);
            box(x0 - 1, sy - 1, fullLen * charW + 2, charH + 2, true);
          }
        }
        completionH = Math.min(matches.length, 8) * (charH + 1) + 4;
      }
    }
  }

  // History below input (also syntax highlighted); a sketch being drawn
  // takes its place, its code highlighted line by line as it streams in.
  let hy = y0 + lineH + 4 + completionH;
  const streamed = sketchPending ? String(system?.fetchPartial || "") : "";
  if (streamed && streamed[0] !== "{") {
    const lines = streamed.split("\u0000")[0].replace(/\s+$/, "").split("\n");
    const fit = Math.max(1, Math.floor((H - charH - 6 - hy) / lineH));
    for (const line of lines.slice(-fit)) {
      drawHighlighted(line, x0, hy, charW, ink, write, font);
      hy += lineH;
    }
  }
  for (let i = 0; !streamed && i < history.length && hy < H - charH - 6; i++) {
    // Dim the history entries
    const entry = history[i];
    const lower = entry.toLowerCase();
    // Navigation commands in dim purple, KidLisp source highlighted but dimmed
    if (COMMANDS.includes(lower) || BUILTIN_COMMANDS.includes(lower)) {
      ink(T.fgMute, T.fgMute - 10, T.fgMute + 10);
      write(entry, { x: x0, y: hy, size: 1, font });
    } else {
      // KidLisp history — dim highlight
      drawHighlighted(entry, x0, hy, charW,
        (r, g, b) => ink(Math.floor(r * 0.4), Math.floor(g * 0.4), Math.floor(b * 0.4)),
        write, font);
    }
    hy += lineH;
  }

  // Message (bottom)
  if (message.length > 0) {
    ink(T.fgDim, T.fgDim - 10, T.fgDim + 20);
    write(message, { x: x0, y: H - charH - 4, size: 1, font });
  }
}

// A sketch answer: plain JSON, or streamed code then \u0000 + JSON. The
// result slot holds 8 KB, so a long drawing's JSON tail can arrive cut
// short; then the code name comes from what's left and the source from
// the streamed text, which is the same program.
function sketchResult(body) {
  const end = body.indexOf("\u0000");
  if (end < 0) {
    try { return JSON.parse(body); } catch (_) { return null; }
  }
  const tail = body.slice(end + 1);
  try { return JSON.parse(tail); } catch (_) {}
  const code = tail.match(/"code":"([0-9A-Za-z]+)"/)?.[1];
  return code ? { code, source: body.slice(0, end).trim() } : null;
}

// Finished fetches, read in paint: the runtime hands system.fetchResult only
// to paint (sim's copy is always null), so reading it in sim lost every
// sketch and fell back to running the word as KidLisp.
function collectFetches(system) {
  if (sketchPending && !system?.fetchPending) {
    const { word, cmd } = sketchPending;
    sketchPending = null;
    const r = sketchResult(String(system?.fetchResult || ""));
    if (r?.source) {
      message = "~> $" + r.code;
      messageFrame = 0;
      globalThis.__kidlispSource = r.source;
      globalThis.__kidlispLabel = "$" + r.code;
      system?.jump?.("lisp");
    } else if (r?.near) {
      message = "did you mean " + r.near + "?";
      messageFrame = 0;
    } else {
      // Skipped, throttled or offline: run it as KidLisp, as before.
      message = "~> lisp";
      messageFrame = 0;
      globalThis.__kidlispSource = cmd;
      globalThis.__kidlispLabel = cmd;
      system?.jump?.("lisp");
    }
    return;
  }
  if (!whistlegraphFetchStarted || whistlegraphFetchConsumed) return;
  if (system?.fetchPending) return;
  const raw = typeof system?.fetchResult === "string" ? system.fetchResult.trim() : "";
  whistlegraphFetchConsumed = true;
  if (!raw) return;
  try {
    installWhistlegraphCommands(JSON.parse(raw));
  } catch (_) {
    // Offline and malformed responses leave the normal native command set intact.
  }
}

const system = "prompt";
export { boot, paint, act, system };
