// List, 2024.1.30.13.18.29.955
// A comprehensive directory of pieces and prompt commands.
// Redesigned 2025.12.31 with categories, tabs, and responsive layout.
// Updated 2026.01.28 with Brushes category and multi-font support.
// Updated 2026.12.05: opens on what people went to this month, ticks the
// pieces that loaded in every browser of the last sweep
// (tests/browser/piece-sweep), and keeps the tabs clear of the back hint.

const { keys, entries } = Object;
const { min, max, floor } = Math;

// 🔤 Font configurations for different display densities
const COMPACT_FONT = "MatrixChunky8"; // 4px char width, great for metadata
const COMPACT_CHAR_WIDTH = 4;
const COMPACT_ROW_HEIGHT = 9;

// 🎨 Color schemes for dark/light mode
const scheme = {
  dark: {
    background: [16, 16, 24],
    headerBg: [24, 24, 36],
    categoryHeader: [140, 160, 220],
    categoryHeaderBg: [32, 32, 48],
    categoryCount: [80, 80, 100],
    pieceName: [100, 220, 150],
    commandName: [255, 200, 100],
    description: [100, 100, 120],
    tabActive: [100, 200, 255],
    tabInactive: [70, 70, 90],
    tabBg: [28, 28, 40],
    scrollbar: [60, 60, 80],
    scrollbarThumb: [100, 120, 180],
    highlight: [255, 255, 100],
    chevron: [80, 100, 140],
    dateText: [80, 100, 140],     // muted date color
    brushCategory: [255, 180, 100], // 🖌️ warm gold for brushes category
    // Per-tab colors
    tabPopular: [255, 120, 80],    // 🔥 orange/red
    tabAll: [100, 180, 255],       // blue
    tabPieces: [100, 220, 150],    // green (matches pieceName)
    tabCommands: [255, 200, 100],  // yellow (matches commandName)
    tabUser: [200, 140, 255],      // @ purple for user pieces
    tabProcessing: [80, 220, 220], // 🎨 cyan/teal for Processing/p5 sketches
  },
  light: {
    background: [240, 240, 245],
    headerBg: [230, 230, 238],
    categoryHeader: [60, 80, 140],
    categoryHeaderBg: [220, 220, 230],
    categoryCount: [140, 140, 160],
    pieceName: [20, 120, 60],
    commandName: [160, 100, 20],
    description: [100, 100, 110],
    tabActive: [40, 100, 180],
    tabInactive: [140, 140, 160],
    tabBg: [225, 225, 235],
    scrollbar: [200, 200, 210],
    scrollbarThumb: [140, 150, 180],
    highlight: [255, 220, 80],
    chevron: [120, 140, 180],
    dateText: [130, 140, 160],    // muted date color
    brushCategory: [200, 120, 40], // 🖌️ warm gold for brushes category
    // Per-tab colors
    tabPopular: [220, 80, 40],     // 🔥 orange/red
    tabAll: [40, 100, 180],        // blue
    tabPieces: [20, 120, 60],      // green (matches pieceName)
    tabCommands: [160, 100, 20],   // yellow (matches commandName)
    tabUser: [140, 80, 200],       // @ purple for user pieces
    tabProcessing: [20, 140, 160], // 🎨 cyan/teal for Processing/p5 sketches
  },
};

// 📁 Category definitions for pieces
const PIECE_CATEGORIES = {
  "🖌️ Brushes": ["line", "rect", "oval", "box", "circle", "shape", "poly", "smear", "blur", "spray", "fill", "wipe", "marker", "sparkle", "pull", "bits", "vary"],
  "🎨 Creative": ["colors", "nopaint", "painting", "plot", "drawings", "doodle", "crop", "download", "pixel", "handprint", "icon", "signature", "brush"],
  "🎵 Audio": ["clock", "tone", "bleep", "chord", "synth", "bubble", "bgm", "colplay", "metronome", "notepat", "sing", "whistlegraph"],
  "📹 Media": ["tape", "video", "camera", "selfie", "cam", "camu", "recorder", "mic", "snap", "cap"],
  "💬 Social": ["chat", "mood", "moods", "field", "scream", "handle", "profile", "me"],
  "🤖 AI Chat": ["sotce", "bf", "gf", "bro", "sis", "dad", "mom", "angel", "gargoyle", "boyfriend", "girlfriend", "brother", "sister"],
  "🎮 Games": ["pong", "snake", "balls", "brick-breaker", "gostop", "spin", "wand", "wiggle"],
  "💼 System": ["prompt", "list", "about", "help", "docs", "api", "debug", "404", "blank"],
  "💰 Wallet": ["wallet", "tezos", "keep", "kept", "mint", "ff", "freaky-flowers"],
  "🌍 World": ["world", "fly", "field", "handtime", "vr"],
  "🔧 Utilities": ["encode", "decode", "baktok", "qr", "resize", "preview"],
};

// 📁 Category definitions for commands (prompts)
const COMMAND_CATEGORIES = {
  "📼 Recording": ["tape", "cut", "tapem"],
  "💬 Social": ["mood", "scream", "nonotifs", "notifs", "channel"],
  "📷 Camera": ["selfie", "cam", "camu"],
  "🎨 Painting": ["print", "mint", "done", "yes!", "p", "pain", "painting:start", "painting:done"],
  "💰 Wallet": ["tezos", "keep"],
  "👤 Account": ["me", "handle", "delete-erase-and-forget-me"],
  "🤖 Companions": ["bro", "sis", "gf", "bf", "bb"],
  "🔗 Links": ["github", "gh", "gmail", "agc", "ucla-syllabus"],
};

// State
let docs = null;
let pieces = {};
let commands = {};
let userPieces = {};     // User-created pieces from MongoDB
let hitStats = {};       // { pieceName: hitCount }
let pieceDates = {};     // { pieceName: { created: Date, author: string } }
let pieceCommits = {};   // { pieceName: { message: string, date: string, author: string, hash: string } }
let currentTab = "all"; // "all" | "pieces" | "commands" | "popular" | "user" | "processing"
let expandedCategories = new Set();
let scroll = 0;
let selectedItem = null;
let anyDown = false;
let layoutMode = "large"; // "tiny" | "small" | "medium" | "large"
let sortBy = "name";     // "name" | "edited" | "hits" | "desc"
let sortDir = "asc";     // "asc" | "desc"
let supplementaryLoaded = false;
let tested = {};         // { pieceName: [loadsThatPassed, loadsTried] } from the last sweep
let testedWhen = "";     // "2026-12-05"
let testedProfiles = 0;  // how many browsers the sweep drove
let touchStartY = null;  // where a press began, to tell a tap from a scroll

// The fonts here have no emoji: a description that carries one shows "?".
const plain = (text) =>
  String(text || "").replace(/[\p{Extended_Pictographic}\u{FE0F}\u{200D}]/gu, "").replace(/\s+/g, " ").trim();

// A piece earns its tick when every browser of the sweep loaded and drew it.
const passes = (name) => tested[name] && tested[name][0] === tested[name][1];

// 🔗 Confirmation modal for navigation
// { name: string, type: "piece"|"command", desc: string, yesBtn, noBtn, hoverYes, hoverNo }
let confirmModal = null;

// UI elements
let tabButtons = [];
let itemButtons = [];
let categoryButtons = [];
let sortButtons = []; // Sort column buttons for "all" tab

// Cached data
let allItems = [];      // Flat list for "all" tab
let pieceItems = [];    // Categorized pieces
let commandItems = [];  // Categorized commands
let popularItems = [];  // Popular pieces sorted by hits
let userItems = [];     // User-created pieces
let processingItems = []; // .js (p5.js) pieces

// 🎨 Processing/.js sketches — hosted via the worker p5 runtime
// (lib/p5-worker.mjs). Listed here until we wire a directory probe.
const PROCESSING_PIECES = [
  { name: "p5-bounce", desc: "bouncing color balls — first .js piece on AC" },
  { name: "process-18", desc: "Casey Reas homage — overlapping circle intersections" },
  { name: "flocking", desc: "Reynolds boids — separation / alignment / cohesion" },
  { name: "mandelbrot", desc: "fractal — click to zoom 2.2×, R to reset" },
  { name: "pick", desc: "mouse picking + tossing — drag orbs to fling them" },
];
let visibleItems = [];  // Currently visible items based on tab + expanded categories

// Layout constants (adjusted per mode)
let ROW_HEIGHT = 14;
let HEADER_HEIGHT = 18;
let TAB_HEIGHT = 14;
let LEFT_MARGIN = 6;
let TAB_OFFSET = 32;     // Offset tabs from left to avoid HUD label overlap
let CONTENT_TOP = 36;

// 🥾 Boot
async function boot({ ui, net, store, params, screen }) {
  // Determine layout mode
  updateLayoutMode(screen);
  
  if (!params[0]) {
    // Start all fetches in parallel
    const docsPromise = net.requestDocs();
    const hitsPromise = fetch("/api/piece-hit?top=150&recent=30").then(r => r.json()).catch(() => ({ pieces: [] }));
    const testedPromise = fetch("/aesthetic.computer/tested-pieces.json").then(r => r.json()).catch(() => null);
    const userPromise = fetch("/api/kidlisp-list?limit=200").then(r => r.json()).catch(() => ({ pieces: [] }));
    const commitsPromise = fetch("/api/piece-commits").then(r => r.json()).catch(() => ({ commits: {} }));

    // Await docs first (essential for rendering the list)
    docs = await docsPromise;

    if (docs) {
      // Separate pieces and commands, filter hidden
      pieces = {};
      commands = {};
      
      if (docs.pieces) {
        keys(docs.pieces).forEach(key => {
          if (!docs.pieces[key].hidden) pieces[key] = { ...docs.pieces[key], desc: plain(docs.pieces[key].desc) };
        });
      }
      if (docs.prompts) {
        keys(docs.prompts).forEach(key => {
          if (!docs.prompts[key].hidden) commands[key] = { ...docs.prompts[key], desc: plain(docs.prompts[key].desc) };
        });
      }
      
      // Build lists from docs (available immediately)
      buildCategorizedLists(ui);
      buildAllList(ui);
      buildPopularList(ui);
      buildUserList(ui);
      buildProcessingList();

      // Restore state
      // ("list:tab:2": the old key remembered "all" for everyone who ever left.)
      currentTab = (await store.retrieve("list:tab:2")) || "popular";
      scroll = (await store.retrieve("list:scroll:" + currentTab)) || 0;
      const savedExpanded = await store.retrieve("list:expanded");
      if (savedExpanded) expandedCategories = new Set(savedExpanded);
      sortBy = (await store.retrieve("list:sortBy")) || "name";
      sortDir = (await store.retrieve("list:sortDir")) || "asc";

      // Build visible items (renders immediately with docs data)
      rebuildVisibleItems(ui);

      // Load supplementary data (hits, user pieces, commits) in background
      loadSupplementaryData(hitsPromise, userPromise, commitsPromise);
      testedPromise.then((result) => {
        if (!result?.pieces) return;
        tested = result.pieces;
        testedWhen = result.when || "";
        testedProfiles = result.profiles?.length || 0;
      });
    }
  } else {
    // Handle-specific pieces (legacy behavior)
    try {
      const response = await fetch(`/media/${params[0]}/pieces`);
      const json = await response.json();
      pieces = json.files.reduce((acc, url) => {
        const parsedUrl = new URL(url);
        const pathSegments = parsedUrl.pathname.split("/").filter(Boolean);
        const key = `${pathSegments[1]}/${pathSegments[3].replace(".mjs", "")}`;
        acc[key] = { desc: "" };
        return acc;
      }, {});
      buildAllList(ui);
      rebuildVisibleItems(ui);
    } catch (err) {
      console.error("Error fetching pieces:", err);
    }
  }
}

// Load supplementary data in background for progressive rendering
function loadSupplementaryData(hitsPromise, userPromise, commitsPromise) {
  hitsPromise.then(result => {
    if (result?.pieces) {
      // `recent` is the last 30 days; an older server answers with lifetime hits.
      result.pieces.forEach(p => { hitStats[p.piece] = p.recent ?? p.hits; });
      buildPopularList();
      buildAllList();
      rebuildVisibleItems();
    }
  });

  userPromise.then(result => {
    if (result?.pieces) {
      result.pieces.forEach(p => {
        const key = p.handle ? `@${p.handle}/${p.code}` : p.code;
        userPieces[key] = {
          desc: p.title || "",
          code: p.code,
          handle: p.handle,
          when: p.when,
        };
      });
      buildUserList();
      rebuildVisibleItems();
    }
  });

  commitsPromise.then(result => {
    pieceCommits = result?.commits || {};
    buildAllList();
    rebuildVisibleItems();
  });

  Promise.all([hitsPromise, userPromise, commitsPromise]).then(() => {
    supplementaryLoaded = true;
  });
}

// Build categorized piece list
function buildCategorizedLists(ui) {
  pieceItems = [];
  commandItems = [];
  
  // Track which pieces/commands are categorized
  const categorizedPieces = new Set();
  const categorizedCommands = new Set();
  
  // Build piece categories
  entries(PIECE_CATEGORIES).forEach(([category, names]) => {
    const items = names.filter(name => pieces[name]).map(name => ({
      name,
      data: pieces[name],
      type: "piece",
    }));
    if (items.length > 0) {
      pieceItems.push({ type: "category", name: category, count: items.length });
      items.forEach(item => {
        pieceItems.push(item);
        categorizedPieces.add(item.name);
      });
    }
  });
  
  // Add uncategorized pieces
  const uncategorizedPieces = keys(pieces).filter(k => !categorizedPieces.has(k)).sort();
  if (uncategorizedPieces.length > 0) {
    pieceItems.push({ type: "category", name: "📦 Other", count: uncategorizedPieces.length });
    uncategorizedPieces.forEach(name => {
      pieceItems.push({ name, data: pieces[name], type: "piece" });
    });
  }
  
  // Build command categories
  entries(COMMAND_CATEGORIES).forEach(([category, names]) => {
    const items = names.filter(name => commands[name]).map(name => ({
      name,
      data: commands[name],
      type: "command",
    }));
    if (items.length > 0) {
      commandItems.push({ type: "category", name: category, count: items.length });
      items.forEach(item => {
        commandItems.push(item);
        categorizedCommands.add(item.name);
      });
    }
  });
  
  // Add uncategorized commands
  const uncategorizedCommands = keys(commands).filter(k => !categorizedCommands.has(k)).sort();
  if (uncategorizedCommands.length > 0) {
    commandItems.push({ type: "category", name: "📋 Other", count: uncategorizedCommands.length });
    uncategorizedCommands.forEach(name => {
      commandItems.push({ name, data: commands[name], type: "command" });
    });
  }
}

// Build flat alphabetical list for "all" tab with sorting support
function buildAllList(ui) {
  const combined = {
    ...Object.fromEntries(keys(pieces).map(k => [k, { ...pieces[k], _type: "piece" }])),
    ...Object.fromEntries(keys(commands).map(k => [k, { ...commands[k], _type: "command" }])),
  };

  allItems = keys(combined).map(name => ({
    name,
    data: combined[name],
    type: combined[name]._type,
    hits: hitStats[name] || 0,
    lastEdit: pieceCommits[name]?.date || pieceDates[name]?.created || null,
    hasDesc: (combined[name]?.desc || "").length > 0,
  }));

  // Sort based on current sort settings
  sortAllItems();
}

// Sort allItems based on sortBy and sortDir
function sortAllItems() {
  const mult = sortDir === "asc" ? 1 : -1;

  allItems.sort((a, b) => {
    let result = 0;

    if (sortBy === "name") {
      result = a.name.localeCompare(b.name);
    } else if (sortBy === "edited") {
      // Sort by last edit date (newest first for desc, oldest for asc)
      const aDate = a.lastEdit ? new Date(a.lastEdit) : new Date(0);
      const bDate = b.lastEdit ? new Date(b.lastEdit) : new Date(0);
      result = aDate - bDate;
    } else if (sortBy === "hits") {
      result = a.hits - b.hits;
    } else if (sortBy === "desc") {
      // Sort by whether has description (yes first), then alphabetically
      if (a.hasDesc === b.hasDesc) {
        result = a.name.localeCompare(b.name);
      } else {
        result = a.hasDesc ? -1 : 1;
      }
    }

    return result * mult;
  });
}

// Build popular list sorted by hit count (Top 100 style)
// Includes both documented pieces AND tracked pieces from hit stats
function buildPopularList(ui) {
  // Start with documented pieces and commands
  const combined = {
    ...Object.fromEntries(keys(pieces).map(k => [k, { ...pieces[k], _type: "piece" }])),
    ...Object.fromEntries(keys(commands).map(k => [k, { ...commands[k], _type: "command" }])),
  };
  
  // Also add any pieces from hit stats that aren't in docs (like KidLisp $xxx pieces)
  keys(hitStats).forEach(name => {
    // Skip probes and addresses with words: `sack~code` is a private link.
    if (!combined[name] && !/[~\/+]|\.env$/.test(name)) {
      combined[name] = { desc: "", _type: "piece" };
    }
  });
  
  // Sort by hits (descending), then alphabetically for ties
  // Add rank number for Top 100 style display
  popularItems = keys(combined)
    .map(name => ({
      name,
      data: combined[name],
      type: combined[name]._type,
      hits: hitStats[name] || 0,
    }))
    .filter(item => item.hits > 0) // Only show items with actual hits
    .sort((a, b) => {
      if (b.hits !== a.hits) return b.hits - a.hits;
      return a.name.localeCompare(b.name);
    })
    .slice(0, 100) // Top 100 only
    .map((item, index) => ({ ...item, rank: index + 1 })); // Add rank
}

// Build processing (p5/.js) list — flat, hand-curated.
function buildProcessingList() {
  processingItems = PROCESSING_PIECES.map((p) => ({
    name: p.name,
    data: { desc: p.desc, _type: "piece" },
    type: "piece",
    hits: hitStats[p.name] || 0,
  }));
}

// Build user pieces list sorted by creation date
function buildUserList(ui) {
  userItems = keys(userPieces)
    .map(name => ({
      name,
      data: userPieces[name],
      type: "user",
      when: userPieces[name].when ? new Date(userPieces[name].when) : null,
    }))
    .sort((a, b) => {
      // Sort by date descending (newest first), null dates last
      if (!a.when && !b.when) return a.name.localeCompare(b.name);
      if (!a.when) return 1;
      if (!b.when) return -1;
      return b.when - a.when;
    });
}

// Rebuild visible items based on current tab and expanded categories
function rebuildVisibleItems(ui) {
  visibleItems = [];
  itemButtons = [];
  categoryButtons = [];
  
  let sourceItems;
  if (currentTab === "all" || layoutMode === "tiny") {
    // Flat list, no categories
    sourceItems = allItems;
    visibleItems = sourceItems.map((item, i) => ({ ...item, y: getContentTop() + i * ROW_HEIGHT }));
  } else if (currentTab === "popular") {
    // Popular list sorted by hits (flat, no categories)
    sourceItems = popularItems;
    visibleItems = sourceItems.map((item, i) => ({ ...item, y: getContentTop() + i * ROW_HEIGHT }));
  } else if (currentTab === "user") {
    // User pieces sorted by date (flat, no categories)
    sourceItems = userItems;
    visibleItems = sourceItems.map((item, i) => ({ ...item, y: getContentTop() + i * ROW_HEIGHT }));
  } else if (currentTab === "processing") {
    // Processing / p5.js sketches (flat, hand-curated)
    sourceItems = processingItems;
    visibleItems = sourceItems.map((item, i) => ({ ...item, y: getContentTop() + i * ROW_HEIGHT }));
  } else {
    // Categorized list (pieces or commands)
    sourceItems = currentTab === "pieces" ? pieceItems : commandItems;
    let y = getContentTop();
    let currentCategory = null;
    let skipUntilNextCategory = false;
    
    sourceItems.forEach((item, i) => {
      if (item.type === "category") {
        currentCategory = item.name;
        skipUntilNextCategory = !expandedCategories.has(currentCategory);
        visibleItems.push({ ...item, y, expanded: !skipUntilNextCategory });
        categoryButtons.push({
          name: currentCategory,
          y,
          height: ROW_HEIGHT,
        });
        y += ROW_HEIGHT;
      } else if (!skipUntilNextCategory) {
        visibleItems.push({ ...item, y });
        y += ROW_HEIGHT;
      }
    });
  }
  
  // Create buttons for items
  visibleItems.forEach((item, i) => {
    if (item.type !== "category") {
      const nameWidth = item.name.length * 6;
      itemButtons.push({
        index: i,
        name: item.name,
        // The whole row: a one-letter name is no target on a phone.
        box: { x: 0, y: item.y, w: 4096, h: ROW_HEIGHT, nameWidth },
        down: false,
      });
    }
  });
}

// Update layout mode based on screen size
function updateLayoutMode(screen) {
  const w = screen.width;
  if (w < 128) layoutMode = "tiny";
  else if (w < 192) layoutMode = "small";
  else if (w < 320) layoutMode = "medium";
  else layoutMode = "large";
  
  // Adjust constants based on mode
  ROW_HEIGHT = { tiny: 10, small: 12, medium: 13, large: 14 }[layoutMode];
  // The label's back hint ("tap to go back") hangs to about y 30, so the tab
  // row starts under it.
  HEADER_HEIGHT = layoutMode === "tiny" ? 12 : 32;
  TAB_HEIGHT = layoutMode === "tiny" ? 0 : (layoutMode === "small" ? 12 : 14);
  CONTENT_TOP = HEADER_HEIGHT + TAB_HEIGHT + 4;
}

// Get effective content top, accounting for sort controls on "all" tab
function getContentTop() {
  if (currentTab === "all" && layoutMode !== "tiny") {
    return CONTENT_TOP + COMPACT_ROW_HEIGHT + 2;
  }
  return CONTENT_TOP;
}

// Get max description length based on mode and screen width
function getMaxDescLength(screen) {
  if (layoutMode === "tiny") return 0;
  const availableWidth = screen.width - LEFT_MARGIN - 60; // Space after name
  return max(0, floor(availableWidth / 6));
}

// Truncate text to fit
function truncate(text, maxLen) {
  if (!text || maxLen <= 0) return "";
  if (text.length <= maxLen) return text;
  return text.slice(0, maxLen - 2) + "..";
}

// Format date to short string (e.g., "2024-12-31" or "6d ago")
function formatShortDate(date) {
  if (!date) return "";
  const d = new Date(date);
  const now = new Date();
  const diffMs = now - d;
  const diffDays = Math.floor(diffMs / (1000 * 60 * 60 * 24));
  
  // If within last 30 days, show relative
  if (diffDays === 0) return "today";
  if (diffDays === 1) return "1d ago";
  if (diffDays < 30) return `${diffDays}d ago`;
  
  // Otherwise show date
  const year = d.getFullYear();
  const month = String(d.getMonth() + 1).padStart(2, '0');
  const day = String(d.getDate()).padStart(2, '0');
  return `${year}-${month}-${day}`;
}

// 🎨 Paint
function paint({ wipe, ink, screen, dark, paintCount }) {
  const pal = dark ? scheme.dark : scheme.light;
  updateLayoutMode(screen);
  
  wipe(pal.background);
  
  // Loading state
  if (!docs && keys(pieces).length === 0) {
    if (paintCount > 8n) {
      ink(pal.pieceName).write("Fetching...", { center: "xy" });
    }
    return;
  }
  
  // Empty state
  if (visibleItems.length === 0) {
    const isLoadingTab = !supplementaryLoaded && (currentTab === "popular" || currentTab === "user");
    ink(pal.description).write(isLoadingTab ? "Loading..." : "No items", { center: "xy" });
    return;
  }
  
  // Content area - draw FIRST so header/tabs mask it
  const maxDescLen = getMaxDescLength(screen);
  const contentBottom = screen.height - 2;
  
  visibleItems.forEach((item, i) => {
    const y = item.y + scroll;
    
    // Skip if off-screen (including header/tab area)
    if (y < getContentTop() || y > contentBottom) return;
    
    if (item.type === "category") {
      // Category header
      if (layoutMode !== "tiny") {
        ink(pal.categoryHeaderBg).box(0, y, screen.width, ROW_HEIGHT);
        
        // Chevron
        const chevron = item.expanded ? "▼" : "▸";
        ink(pal.chevron).write(chevron, { x: LEFT_MARGIN, y: y + 1 });
        
        // Category name (special color for Brushes)
        const isBrushes = item.name.includes("Brushes");
        const catColor = isBrushes ? pal.brushCategory : pal.categoryHeader;
        ink(catColor).write(plain(item.name), { x: LEFT_MARGIN + 10, y: y + 1 });
        
        // Count (using compact font, right-aligned)
        const countStr = `${item.count}`;
        const countWidth = countStr.length * COMPACT_CHAR_WIDTH;
        ink(pal.categoryCount).write(countStr, { 
          x: screen.width - countWidth - 6, 
          y: y + 2 
        }, undefined, undefined, false, COMPACT_FONT);
      }
    } else {
      // Item row
      const btn = itemButtons.find(b => b.name === item.name);
      const isHighlighted = btn?.down || selectedItem === item.name;
      
      // Highlight background
      if (isHighlighted) {
        ink(pal.highlight, 60).box(0, y, screen.width, ROW_HEIGHT);
      }
      
      // Item name (colored by type)
      let nameColor;
      if (item.type === "user") nameColor = pal.tabUser;
      else if (item.type === "piece") nameColor = pal.pieceName;
      else nameColor = pal.commandName;
      
      // In Top 100 tab, show rank number prefix
      let nameX = LEFT_MARGIN;
      if (currentTab === "popular" && item.rank && layoutMode !== "tiny") {
        // Draw rank number (e.g., #1, #12, #100)
        const rankText = `#${item.rank}`;
        const rankWidth = rankText.length * COMPACT_CHAR_WIDTH;
        ink(pal.tabPopular).write(rankText, { x: LEFT_MARGIN, y: y + 2 }, undefined, undefined, false, COMPACT_FONT);
        nameX = LEFT_MARGIN + rankWidth + 4; // Offset name after rank
      }
      
      // ✓ in the margin: loaded in every browser of the last sweep.
      if (passes(item.name)) {
        ink(pal.pieceName).line(0, y + 6, 1, y + 8).line(1, y + 8, 3, y + 4);
      }

      const indent = layoutMode === "tiny" ? 0 : (currentTab === "all" || currentTab === "user" ? 0 : (currentTab === "popular" ? 0 : 8));
      ink(isHighlighted ? pal.highlight : nameColor).write(item.name, { 
        x: nameX + indent, 
        y: y + 1 
      });
      
      // Show hit count in Top 100 tab (use compact font for metadata, right-aligned)
      if (currentTab === "popular" && item.hits > 0 && layoutMode !== "tiny") {
        const hitText = item.hits >= 1000 ? `${(item.hits / 1000).toFixed(1)}k` : `${item.hits}`;
        // Position at right edge with compact font
        const hitWidth = hitText.length * COMPACT_CHAR_WIDTH;
        const hitX = screen.width - hitWidth - 6;
        ink(pal.categoryCount).write(hitText, { x: hitX, y: y + 2 }, undefined, undefined, false, COMPACT_FONT);
        // What it is, when the row has room between the name and the count.
        const descX = nameX + item.name.length * 6 + 8;
        const room = floor((hitX - descX - 6) / 6);
        if (room > 10 && item.data?.desc) {
          ink(pal.description).write(truncate(item.data.desc, room), { x: descX, y: y + 1 });
        }
      }
      // Show date in user tab (use compact font for metadata)
      else if (currentTab === "user" && item.when && layoutMode !== "tiny") {
        const dateStr = formatShortDate(item.when);
        // Position at right edge with compact font
        const dateWidth = dateStr.length * COMPACT_CHAR_WIDTH;
        const dateX = screen.width - dateWidth - 6;
        ink(pal.dateText).write(dateStr, { x: dateX, y: y + 2 }, undefined, undefined, false, COMPACT_FONT);
      }
      // Show metadata in All tab OR description in other tabs
      else if (currentTab === "all" && layoutMode !== "tiny") {
        // In All tab, show last edit date OR commit message based on sortBy
        const commit = pieceCommits[item.name];

        if (sortBy === "edited" && commit?.date) {
          // When sorted by edited, show the date
          const dateStr = formatShortDate(commit.date);
          const dateWidth = dateStr.length * COMPACT_CHAR_WIDTH;
          const dateX = screen.width - dateWidth - 6;
          ink(pal.dateText).write(dateStr, { x: dateX, y: y + 2 }, undefined, undefined, false, COMPACT_FONT);
        } else if (commit?.message && maxDescLen > 20) {
          // Show last commit message if available
          const descX = LEFT_MARGIN + item.name.length * 6 + 8 + indent;
          const remainingSpace = floor((screen.width - descX - 4) / 6);
          const commitMsg = truncate(commit.message, min(maxDescLen, remainingSpace));
          ink(pal.description, 180).write(commitMsg, { x: descX, y: y + 1 });
        } else if (maxDescLen > 0 && item.data?.desc) {
          // Fallback to description if no commit
          const descX = LEFT_MARGIN + item.name.length * 6 + 8 + indent;
          const remainingSpace = floor((screen.width - descX - 4) / 6);
          const desc = truncate(item.data.desc, min(maxDescLen, remainingSpace));
          ink(pal.description).write(desc, { x: descX, y: y + 1 });
        }
      }
      // Description (if space allows and not in popular/user/all tab)
      else if (maxDescLen > 0 && item.data?.desc && currentTab !== "popular" && currentTab !== "user" && currentTab !== "all") {
        const descX = LEFT_MARGIN + item.name.length * 6 + 8 + indent;
        const remainingSpace = floor((screen.width - descX - 4) / 6);
        const desc = truncate(item.data.desc, min(maxDescLen, remainingSpace));
        ink(pal.description).write(desc, { x: descX, y: y + 1 });
      }
    }
  });
  
  // Scrollbar (if needed)
  const totalHeight = visibleItems.length * ROW_HEIGHT;
  const effectiveTop = getContentTop();
  const viewHeight = screen.height - effectiveTop;
  if (totalHeight > viewHeight) {
    const scrollbarHeight = max(10, (viewHeight / totalHeight) * viewHeight);
    const scrollbarY = effectiveTop + (-scroll / totalHeight) * viewHeight;

    ink(pal.scrollbar).box(screen.width - 3, effectiveTop, 2, viewHeight);
    ink(pal.scrollbarThumb).box(screen.width - 3, scrollbarY, 2, scrollbarHeight);
  }
  
  // === HEADER & TABS (drawn LAST to mask scrolling content) ===
  
  // Header background (masks content)
  ink(pal.headerBg).box(0, 0, screen.width, HEADER_HEIGHT);
  
  // Item count in header
  const countText = `${visibleItems.filter(i => i.type !== "category").length}`;
  if (layoutMode !== "tiny") {
    ink(pal.categoryCount).write(countText, { x: screen.width - countText.length * 6 - 4, y: 4 });
  }
  
  // Legend, right of the back hint: what the tick means and when it was earned.
  if (layoutMode !== "tiny" && testedWhen) {
    // The hint beside the label reaches x 96; a phone gets the short form.
    const full = `loads in ${testedProfiles} browsers ${testedWhen.slice(5)}`;
    const legend = screen.width - full.length * COMPACT_CHAR_WIDTH - 12 > 96
      ? full : `${testedProfiles} browsers ${testedWhen.slice(5)}`;
    const legendW = legend.length * COMPACT_CHAR_WIDTH;
    const legendX = screen.width - legendW - 4;
    if (legendX - 8 > 96) {
      ink(pal.pieceName).line(legendX - 7, 23, legendX - 6, 25).line(legendX - 6, 25, legendX - 4, 21);
      ink(pal.categoryCount).write(legend, { x: legendX, y: 20 }, undefined, undefined, false, COMPACT_FONT);
    }
  }

  // Tabs (not in tiny mode)
  if (layoutMode !== "tiny") {
    const tabY = HEADER_HEIGHT + 1;
    
    // Tab bar background (masks content, extended for sort controls on "all" tab)
    const tabBgHeight = TAB_HEIGHT + 2 + (currentTab === "all" ? COMPACT_ROW_HEIGHT + 4 : 0);
    ink(pal.tabBg).box(0, tabY - 1, screen.width, tabBgHeight);
    
    // Tab color map
    const tabColors = {
      popular: pal.tabPopular,
      all: pal.tabAll,
      pieces: pal.tabPieces,
      commands: pal.tabCommands,
      user: pal.tabUser,
      processing: pal.tabProcessing,
    };

    const tabs = layoutMode === "small"
      ? [["popular", "Top"], ["all", "All"], ["pieces", "Pcs"], ["commands", "Cmd"], ["processing", "P5"], ["user", "@"]]
      : [["popular", "Top"], ["all", "All"], ["pieces", "Pieces"], ["commands", "Cmds"], ["processing", "Processing"], ["user", "@User"]];
    
    // The row sits under the label and its hint now, so it starts at the margin.
    let tabX = LEFT_MARGIN + 2;
    const tabGap = layoutMode === "small" ? 2 : 6;
    tabButtons = []; // Reset
    tabs.forEach(([id, label]) => {
      const isActive = currentTab === id;
      const tabWidth = label.length * 6 + 8;
      const tabColor = tabColors[id] || pal.tabActive;
      
      if (isActive) {
        // Active tab: colored background, dark text
        ink(tabColor).box(tabX - 2, tabY, tabWidth, TAB_HEIGHT - 2);
        ink(pal.background).write(label, { x: tabX + 2, y: tabY + 2 });
      } else {
        // Inactive tab: colored text, no background
        ink(tabColor, 180).write(label, { x: tabX + 2, y: tabY + 2 });
      }
      
      tabButtons.push({ id, x: tabX - 2, y: tabY, w: tabWidth, h: TAB_HEIGHT });
      tabX += tabWidth + tabGap;
    });

    // Sort controls (only for "all" tab)
    if (currentTab === "all") {
      const sortY = tabY + TAB_HEIGHT + 2;
      const sortLabels = layoutMode === "small"
        ? [["name", "Name"], ["desc", "Desc"], ["edited", "Edit"], ["hits", "Hits"]]
        : [["name", "Name"], ["desc", "Desc?"], ["edited", "Edited"], ["hits", "Hits"]];

      sortButtons = [];
      let sortX = LEFT_MARGIN;

      sortLabels.forEach(([id, label]) => {
        const isActive = sortBy === id;
        const arrow = isActive ? (sortDir === "asc" ? "↑" : "↓") : "";
        const displayLabel = `${label}${arrow}`;
        const btnWidth = displayLabel.length * COMPACT_CHAR_WIDTH + 4;

        // Draw sort button
        if (isActive) {
          ink(pal.tabAll, 100).box(sortX, sortY, btnWidth, COMPACT_ROW_HEIGHT);
        }
        ink(isActive ? pal.tabAll : pal.tabInactive).write(
          displayLabel,
          { x: sortX + 2, y: sortY + 1 },
          undefined, undefined, false, COMPACT_FONT
        );

        sortButtons.push({ id, x: sortX, y: sortY, w: btnWidth, h: COMPACT_ROW_HEIGHT });
        sortX += btnWidth + 4;
      });
    }
  }

  // === CONFIRMATION MODAL (overlay over everything) ===
  if (confirmModal) {
    const { name, type, desc } = confirmModal;
    
    // Semi-transparent dark backdrop
    ink(12, 12, 20, 220).box(0, 0, screen.width, screen.height);
    
    // Calculate modal dimensions
    const hasDesc = desc && desc.length > 0;
    const modalW = min(screen.width - 16, 160);
    const modalH = hasDesc ? 68 : 54;
    const modalX = floor((screen.width - modalW) / 2);
    const modalY = floor((screen.height - modalH) / 2);
    
    // Modal background
    ink(pal.headerBg).box(modalX, modalY, modalW, modalH);
    ink(pal.categoryHeader).box(modalX, modalY, modalW, modalH, "outline");
    ink(pal.categoryHeader, 120).box(modalX + 1, modalY, modalW - 2, 1); // Top highlight
    
    // Action label
    const actionLabel = type === "user" ? "Open user piece?" : (type === "piece" ? "Open piece?" : "Run command?");
    let labelColor;
    if (type === "user") labelColor = pal.tabUser;
    else if (type === "piece") labelColor = pal.pieceName;
    else labelColor = pal.commandName;
    ink(labelColor).write(actionLabel, { x: modalX + 6, y: modalY + 4 });
    
    // Name
    const maxNameLen = floor((modalW - 12) / 6);
    const truncName = name.length > maxNameLen ? name.slice(0, maxNameLen - 1) + "…" : name;
    ink(255, 255, 255).write(truncName, { x: modalX + 6, y: modalY + 16 });
    
    // Description (if available)
    if (hasDesc) {
      const maxDescLen = floor((modalW - 12) / 6);
      const truncDesc = desc.length > maxDescLen ? desc.slice(0, maxDescLen - 1) + "…" : desc;
      ink(pal.description).write(truncDesc, { x: modalX + 6, y: modalY + 28 });
    }
    
    // Buttons
    const btnW = 32;
    const btnH = 14;
    const btnY = modalY + modalH - btnH - 6;
    const btnGap = 10;
    const totalBtnW = btnW * 2 + btnGap;
    const btnStartX = modalX + floor((modalW - totalBtnW) / 2);
    
    // Store button positions for hit detection
    confirmModal.yesBtn = { x: btnStartX, y: btnY, w: btnW, h: btnH };
    confirmModal.noBtn = { x: btnStartX + btnW + btnGap, y: btnY, w: btnW, h: btnH };
    
    // Yes button - green theme
    const yesHover = confirmModal.hoverYes;
    ink(yesHover ? [60, 140, 60] : [40, 90, 40]).box(btnStartX, btnY, btnW, btnH);
    ink(yesHover ? [100, 200, 100] : [70, 130, 70]).box(btnStartX, btnY, btnW, btnH, "outline");
    ink(yesHover ? [180, 255, 180] : [150, 220, 150]).write("yes", { x: btnStartX + 7, y: btnY + 3 });
    
    // No button - red theme
    const noHover = confirmModal.hoverNo;
    ink(noHover ? [140, 50, 50] : [90, 35, 35]).box(btnStartX + btnW + btnGap, btnY, btnW, btnH);
    ink(noHover ? [200, 90, 90] : [130, 60, 60]).box(btnStartX + btnW + btnGap, btnY, btnW, btnH, "outline");
    ink(noHover ? [255, 180, 180] : [220, 150, 150]).write("no", { x: btnStartX + btnW + btnGap + 9, y: btnY + 3 });
  }
}

// 🎪 Act
function act({ event: e, screen, hud, piece, jump, needsPaint, geo, beep }) {
  updateLayoutMode(screen);
  
  // === CONFIRMATION MODAL intercepts all events ===
  if (confirmModal) {
    const { yesBtn, noBtn, name } = confirmModal;
    
    // Handle hover states
    if (e.is("move") || e.is("draw")) {
      if (yesBtn && noBtn) {
        confirmModal.hoverYes = e.x >= yesBtn.x && e.x < yesBtn.x + yesBtn.w &&
                                 e.y >= yesBtn.y && e.y < yesBtn.y + yesBtn.h;
        confirmModal.hoverNo = e.x >= noBtn.x && e.x < noBtn.x + noBtn.w &&
                                e.y >= noBtn.y && e.y < noBtn.y + noBtn.h;
        needsPaint();
      }
    }
    
    // Handle clicks
    if (e.is("lift") || e.is("touch")) {
      if (yesBtn && noBtn) {
        const clickedYes = e.x >= yesBtn.x && e.x < yesBtn.x + yesBtn.w &&
                           e.y >= yesBtn.y && e.y < yesBtn.y + yesBtn.h;
        const clickedNo = e.x >= noBtn.x && e.x < noBtn.x + noBtn.w &&
                          e.y >= noBtn.y && e.y < noBtn.y + noBtn.h;
        
        if (clickedYes) {
          beep?.();
          hud.label(piece);
          jump("prompt~" + name);
          confirmModal = null;
        } else if (clickedNo || true) {
          // Clicking No or anywhere else closes modal
          beep?.();
          confirmModal = null;
          hud.label(piece);
          needsPaint();
        }
      }
    }
    
    // Escape key closes modal
    if (e.is("keyboard:down:escape")) {
      beep?.();
      confirmModal = null;
      hud.label(piece);
      needsPaint();
    }
    
    return; // Block all other interactions when modal is open
  }
  
  // Scroll handling
  if (e.is("scroll")) {
    scroll -= e.y;
    clampScroll(screen);
    needsPaint();
    return;
  }
  
  // A press that travels is a scroll, not a tap: let go of the row.
  if (e.is("touch")) touchStartY = e.y;
  if (anyDown && e.is("draw:1") && touchStartY !== null && Math.abs(e.y - touchStartY) > 4) {
    anyDown = false;
    selectedItem = null;
    itemButtons.forEach(b => b.down = false);
    hud.label(piece);
  }

  // Drag scrolling
  if (!anyDown && e.is("draw:1")) {
    scroll += e.delta.y;
    clampScroll(screen);
    needsPaint();
  }
  
  // Tab clicks
  if (e.is("touch") && layoutMode !== "tiny") {
    tabButtons.forEach(tab => {
      if (e.x >= tab.x && e.x <= tab.x + tab.w &&
          e.y >= tab.y && e.y <= tab.y + tab.h) {
        if (currentTab !== tab.id) {
          currentTab = tab.id;
          scroll = 0;
          rebuildVisibleItems();
          needsPaint();
        }
      }
    });
  }

  // Sort button clicks (only for "all" tab)
  if (e.is("touch") && layoutMode !== "tiny" && currentTab === "all") {
    sortButtons.forEach(btn => {
      if (e.x >= btn.x && e.x <= btn.x + btn.w &&
          e.y >= btn.y && e.y <= btn.y + btn.h) {
        // Toggle sort direction if clicking same column, otherwise switch column
        if (sortBy === btn.id) {
          sortDir = sortDir === "asc" ? "desc" : "asc";
        } else {
          sortBy = btn.id;
          sortDir = btn.id === "name" || btn.id === "desc" ? "asc" : "desc";
        }
        beep?.();
        sortAllItems();
        rebuildVisibleItems();
        needsPaint();
      }
    });
  }

  // Category expand/collapse
  if (e.is("touch") && layoutMode !== "tiny" && currentTab !== "all") {
    categoryButtons.forEach(cat => {
      const y = cat.y + scroll;
      if (e.x >= 0 && e.x <= screen.width && 
          e.y >= y && e.y <= y + cat.height) {
        if (expandedCategories.has(cat.name)) {
          expandedCategories.delete(cat.name);
        } else {
          expandedCategories.add(cat.name);
        }
        rebuildVisibleItems();
        needsPaint();
      }
    });
  }
  
  // Item interactions
  itemButtons.forEach((btn, i) => {
    const y = btn.box.y + scroll;
    // The row answers, below the header and tabs only.
    const inBounds = e.x >= btn.box.x && e.x <= btn.box.x + btn.box.w &&
                     e.y >= y && e.y < y + btn.box.h && e.y >= getContentTop();
    
    if (e.is("touch") && inBounds) {
      btn.down = true;
      anyDown = true;
      selectedItem = btn.name;
      hud.label(btn.name, "white");
      needsPaint();
    }
    
    if (e.is("lift") && btn.down) {
      btn.down = false;
      anyDown = false;
      // Show confirmation modal instead of jumping directly
      const item = visibleItems.find(i => i.name === btn.name);
      confirmModal = {
        name: btn.name,
        type: item?.type || "piece",
        desc: item?.data?.desc || "",
        yesBtn: null,
        noBtn: null,
        hoverYes: false,
        hoverNo: false,
      };
      beep?.();
      needsPaint();
    }
    
    if (e.is("draw:1") && anyDown && inBounds && !btn.down) {
      // Rollover while dragging
      itemButtons.forEach(b => b.down = false);
      btn.down = true;
      selectedItem = btn.name;
      hud.label(btn.name, "white");
      needsPaint();
    }
  });
  
  // Cancel on lift outside
  if (e.is("lift")) {
    anyDown = false;
    itemButtons.forEach(b => b.down = false);
    hud.label(piece);
    needsPaint();
  }
}

// Clamp scroll to valid range
function clampScroll(screen) {
  const totalHeight = visibleItems.length * ROW_HEIGHT;
  const viewHeight = screen.height - getContentTop();
  const maxScroll = 0;
  const minScroll = -max(0, totalHeight - viewHeight);
  scroll = max(minScroll, min(maxScroll, scroll));
}

// 👋 Leave
function leave({ store }) {
  store["list:tab:2"] = currentTab;
  store["list:scroll:" + currentTab] = scroll;
  store["list:expanded"] = Array.from(expandedCategories);
  store["list:sortBy"] = sortBy;
  store["list:sortDir"] = sortDir;
  store.persist("list:tab:2", "list:scroll:" + currentTab, "list:expanded", "list:sortBy", "list:sortDir");
}

// 📰 Meta
function meta() {
  return {
    title: "List",
    desc: "What people open here, and every system piece and prompt command.",
  };
}

export { boot, paint, act, leave, meta };
