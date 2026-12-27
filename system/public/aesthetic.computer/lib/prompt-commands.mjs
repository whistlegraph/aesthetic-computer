// Prompt Commands Registry
// Centralized documentation for prompt commands used by chat.mjs modal and prompt.mjs

// Command descriptions for the link confirmation modal in chat
// These provide context about what each command does before execution
export const commandDescriptions = {
  // 🛒 Shop & Commerce
  shop: "Open the Aesthetic Computer shop",
  
  // 🎨 Painting Transform Commands
  flip: "Flip your painting vertically",
  flop: "Flip your painting horizontally", 
  right: "Rotate your painting 90° clockwise",
  left: "Rotate your painting 90° counter-clockwise",
  wipe: "Clear your painting canvas",
  
  // 📼 Recording Commands
  tape: "Start recording a tape",
  "tape:cut": "Stop recording and save tape",
  cut: "Stop recording and save tape",
  video: "Open video player/editor",
  
  // 🎄 Pipeline Commands
  merry: "Run a sequence of pieces",
  merryo: "Run a looping sequence of pieces",
  stop: "Stop current merry pipeline",
  "merry:stop": "Stop current merry pipeline",
  
  // 👤 Profile & Identity
  me: "View your profile",
  profile: "View your profile",
  handle: "Set or view your handle",
  login: "Log in to your account",
  logout: "Log out of your account",

  // Sacks
  sack: "Share files by link or open a sack by code",
  delete: "Use delete sack to choose a sack, or delete sack followed by its code, then confirm the move to Trash",
  trash: "Restore a sack at its original link or delete it forever to free space",
  
  // 🔔 Notifications
  notifs: "Enable notifications",
  nonotifs: "Disable notifications",
  scream: "Scream over every screen",

  // 🔊 Sound
  volume: "Set how loud everything is, 0 to 100",
  
  // 📷 Camera
  selfie: "Take a selfie",
  camera: "Open camera",
  camu: "Camera utilities",
  
  // 🖼️ Painting Management  
  print: "Print your painting",
  mint: "Mint your painting as NFT",
  painting: "View a painting and replay its steps",
  new: "Start a painting with new width height",
  no: "Undo a painting edit",
  yes: "Redo a painting edit",
  "no!": "Reset the painting",
  hide: "Unlist your painting with hide #code. The direct link still works",
  unhide: "List your painting again with unhide #code",
  nuke: "Unlist your painting and request removal of its AT Protocol record after confirmation",
  "painting:start": "Start a new painting",
  "painting:done": "Finish current painting",
  done: "Publish your painting and open its #code",
  "yes!": "Confirm and finish painting",
  download: "Download your painting",
  
  // 🎵 Sound & Music
  tone: "Play a tone",
  bgm: "Background music controls",
  sing: "Open singing interface",
  song: "Play/create a song",
  melody: "Create a melody",
  metronome: "Start metronome",
  sfx: "Sound effects",
  whistle: "Whistle sound",
  bleep: "Bleep sound",
  
  // 🎮 Interactive Pieces
  wand: "Magic wand tool",
  sparkle: "Sparkle effect",
  bubble: "Bubble effect",
  starfield: "Starfield visualization",
  
  // ✏️ Drawing Tools
  line: "Freehand brush with width, color and opacity, e.g. line:5 hotpink 128",
  box: "Drag to paint a rectangle",
  oval: "Draw ovals",
  rect: "Draw rectangles",
  plot: "Plot points",
  shape: "Shape tool",
  smear: "Smear tool",
  brush: "Brush tool",
  stamp: "Stamp tool",
  handprint: "Handprint stamp",
  
  // 🔧 Utilities
  exit: "Quit the AC app or close this tab",
  quit: "Quit the AC app or close this tab",
  zoom: "Zoom in/out",
  paste: "Paste from clipboard",
  encode: "Encode data",
  decode: "Decode data",
  
  // 💬 Social
  chat: "Open chat",
  channel: "Join a channel",

  // 📅 Calendar
  cal: "Calendar — view and add appointments",
  
  // 📱 Platform
  "at": "Open ATProto pages",
  
  // 🎪 Fun & Games
  "freaky-flowers": "Freaky flowers animation",
  "scawy-snake": "Scary snake game",
  gargoyle: "Gargoyle piece",
  liar: "Liar game",
  
  // 👨‍👩‍👧‍👦 Relationships (AI companions)
  girlfriend: "AI girlfriend chat",
  boyfriend: "AI boyfriend chat",
  mom: "AI mom chat",
  dad: "AI dad chat",
  husband: "AI husband chat",
  wife: "AI wife chat",
  kid: "AI kid chat",
  brother: "AI brother chat",
  sister: "AI sister chat",
  
  // 🎓 Learning
  word: "Word of the day",
  bits: "Learn about bits",
  l5: "Open the L5 try page",
  l5learn: "Open the L5 try page",
  l5docs: "Open L5 compatibility docs",
  processing: "Open the Processing try page",
  processinglearn: "Open the Processing try page",
  processingdocs: "Open Processing compatibility docs",
  
  // 🔗 External
  whistlegraph: "Whistlegraph website",
  wg: "Whistlegraph (short)",
  wgr: "Whistlegraph radio",
  score: "Open the Aesthetic Computer score",
  
  // 📻 Radio
  r8dio: "Play R8dio.dk live stream",
  r8Dio: "Play R8dio.dk live stream",
  radio: "Play R8dio.dk live stream",
  "r8dio:web": "Open R8dio.dk website",
  "r8Dio:web": "Open R8dio.dk website",
  "radio:web": "Open R8dio.dk website",
  
  // 🤖 Admin Commands
  patch: "Spawn a PR agent (admin only)",

  // 🎯 Rax
  aesel: "Ask for a fix with aesel <request> or aesel rax <request>. See aesel status. Download a reviewed patch with aesel patch ID.",
  rax: "Drop into rax, the world under the prompt (rax <room> for a room)",
  botbop: "Land on heads in rax's side-on arena (botbop <name> for your own)",
};

// Get a description for a command, with fallback
export function getCommandDescription(command) {
  if (!command) return null;
  
  // Normalize the command (lowercase, trim)
  const normalized = command.toLowerCase().trim();
  
  // Direct lookup
  if (commandDescriptions[normalized]) {
    return commandDescriptions[normalized];
  }
  
  // Check for commands with parameters (e.g., "shop/item" -> "shop")
  const baseCommand = normalized.split(/[\s\/]/)[0];
  if (commandDescriptions[baseCommand]) {
    return commandDescriptions[baseCommand];
  }
  
  // Check for colon-prefixed variants (e.g., "tape:add" -> check "tape")
  const colonBase = normalized.split(":")[0];
  if (colonBase !== normalized && commandDescriptions[colonBase]) {
    return commandDescriptions[colonBase];
  }
  
  return null;
}

// Check if a command is a "prompt-only" command (doesn't load a piece)
// These commands execute immediately and return to prompt
export const promptOnlyCommands = new Set([
  "flip", "flop", "right", "left", "wipe",
  "cut", "tape:cut", "stop", "merry:stop",
  "notifs", "nonotifs", "scream",
  "download", "done", "yes!", "painting:done",
]);

export function isPromptOnlyCommand(command) {
  if (!command) return false;
  const normalized = command.toLowerCase().trim();
  return promptOnlyCommands.has(normalized);
}
