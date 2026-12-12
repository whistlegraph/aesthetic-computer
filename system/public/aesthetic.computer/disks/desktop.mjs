// Desktop, 2024.12.27 → 2026.12.11
// Download page for the Aesthetic Computer desktop app.
// Offers only the builds silo's release manifest lists, so no button 404s.
// Detects if running inside Electron app and shows update status.

import { Android, MacOS, iOS } from "../lib/platform.mjs";

const PLATFORMS = [
  { name: "mac", label: "Mac" },
  { name: "win", label: "Windows" },
  { name: "linux", label: "Linux" },
];

// The current release; `urls` holds a download per platform that has a build.
let releaseInfo = { version: null, publishedAt: null, urls: {}, loaded: false };

// Electron app info (if running in desktop app)
let electronApp = null;
let isElectron = false;
let updateStatus = null; // 'up-to-date', 'update-available', 'unknown'

let platform, downloadUrl, platformLabel;
let buttons = [];
let animFrame = 0;
let hoverPlatform = null;
let pulsePhase = 0;
let TB;
let currentScreen;

// Fetch release data from silo
async function fetchReleaseInfo() {
  try {
    const response = await fetch(
      "https://silo.aesthetic.computer/desktop/latest"
    );
    if (!response.ok) throw new Error("Failed to fetch release");
    const data = await response.json();

    releaseInfo.version = data.version || null;
    releaseInfo.publishedAt = data.publishedAt ? new Date(data.publishedAt) : null;
    for (const { name } of PLATFORMS) {
      const url = data.platforms?.[name]?.url;
      if (url) releaseInfo.urls[name] = url;
    }
    releaseInfo.loaded = true;

    // Check update status if running in Electron
    checkUpdateStatus();
  } catch (err) {
    console.warn("Could not fetch release info:", err);
    releaseInfo.loaded = true; // With no manifest there is nothing to offer.
  }
  if (currentScreen) createButtons(currentScreen);
}

// What the line above the buttons says to a browser visitor.
function statusLine() {
  if (!releaseInfo.loaded) return "...";
  const offered = PLATFORMS.filter((p) => releaseInfo.urls[p.name]);
  if (!offered.length) return "No download right now";
  if (releaseInfo.urls[platform]) return `${platformLabel} detected`;
  if (platform) return `No ${platformLabel} build yet`;
  return `For ${offered.map((p) => p.label).join(" + ")}`; // A phone or tablet.
}

// Compare semver versions
function compareVersions(v1, v2) {
  const parts1 = v1.split('.').map(Number);
  const parts2 = v2.split('.').map(Number);
  for (let i = 0; i < Math.max(parts1.length, parts2.length); i++) {
    const p1 = parts1[i] || 0;
    const p2 = parts2[i] || 0;
    if (p1 > p2) return 1;
    if (p1 < p2) return -1;
  }
  return 0;
}

// Check if app needs update
function checkUpdateStatus() {
  if (!isElectron || !electronApp || !releaseInfo.loaded) {
    updateStatus = null;
    return;
  }
  
  const currentVer = electronApp.version;
  const latestVer = releaseInfo.version;
  
  if (!currentVer || !latestVer) {
    updateStatus = 'unknown';
    return;
  }
  
  const cmp = compareVersions(latestVer, currentVer);
  if (cmp > 0) {
    updateStatus = 'update-available';
  } else {
    updateStatus = 'up-to-date';
  }
}

// 🥾 Boot
async function boot($) {
  const { wipe, cursor, screen, ui: { TextButton } } = $;
  TB = TextButton;
  currentScreen = screen;
  wipe(15, 8, 25);
  cursor("native");
  
  // Detect if running in Electron app
  if (typeof window !== "undefined") {
    // Check for injected Electron app info (set by development.html webview)
    if (window.acElectronApp) {
      isElectron = true;
      electronApp = window.acElectronApp;
      console.log("🖥️ Running in Electron app:", electronApp);
    } else if (/Electron/i.test(navigator.userAgent || "")) {
      // Fallback: detect via user agent
      isElectron = true;
      console.log("🖥️ Running in Electron (detected via UA)");
    }
  }
  
  // Detect platform. A phone names a desktop system in its user agent too
  // (iPhone: "like Mac OS X", Android: "Linux"), so rule phones out first.
  const ua = globalThis.navigator?.userAgent || "";
  if (iOS || Android) {
    platform = null;
  } else if (MacOS) {
    platform = "mac";
    platformLabel = "macOS";
  } else if (/Windows/i.test(ua)) {
    platform = "win";
    platformLabel = "Windows";
  } else if (/Linux|X11/i.test(ua) && !/CrOS/i.test(ua)) {
    platform = "linux";
    platformLabel = "Linux";
  } else {
    platform = null;
  }
  
  createButtons(screen);
  
  // Fetch release info in background
  fetchReleaseInfo();
}

function createButtons(screen) {
  currentScreen = screen;
  const isMobile = screen.width < 400;
  const isCompact = screen.height < 280;
  
  buttons = [];
  
  // Position buttons lower to avoid text overlap
  const btnY = isCompact ? 110 : 150;
  const btnGap = isMobile ? 8 : 14;
  
  const platforms = PLATFORMS.filter((p) => releaseInfo.urls[p.name]);
  
  // Calculate total width to center all buttons
  const charWidth = 6;
  const padding = 12;
  const btnWidths = platforms.map(p => p.label.length * charWidth + padding);
  const totalWidth = btnWidths.reduce((a, b) => a + b, 0) + btnGap * (platforms.length - 1);
  let x = Math.floor(screen.width / 2 - totalWidth / 2);
  
  platforms.forEach((p, i) => {
    buttons.push({
      ...p,
      btn: new TB(p.label, { x, y: btnY }),
      isPrimary: p.name === platform,
    });
    x += btnWidths[i] + btnGap;
  });
}

// 🎨 Paint
function paint($) {
  const { wipe, ink, write, screen, line, box, num: { wave } } = $;
  
  // Animated background gradient
  const bgPulse = wave(pulsePhase * 0.02) * 3;
  wipe(15 + bgPulse, 8 + bgPulse, 25 + bgPulse * 2);
  
  const cx = screen.width / 2;
  const isCompact = screen.height < 280;
  
  // Layout
  let y = isCompact ? 20 : 32;
  const spacing = isCompact ? 14 : 18;
  
  // Animated title with color cycling
  const titleHue = (animFrame * 0.5) % 360;
  const r = 180 + Math.sin(titleHue * 0.017) * 75;
  const g = 100 + Math.sin(titleHue * 0.017 + 2) * 50;
  const b = 255;
  ink(r, g, b).write("AESTHETIC COMPUTER", { x: cx, y, center: "x" });
  y += spacing;
  
  // Subtitle with subtle pulse
  const subAlpha = 180 + wave(pulsePhase * 0.05) * 40;
  ink(200, 180, 220, subAlpha).write("DESKTOP", { x: cx, y, center: "x" });
  y += spacing;
  
  // Version info - different display for Electron vs browser
  if (isElectron && electronApp) {
    const currentVer = electronApp.version || "?";
    const latestVer = releaseInfo.loaded ? releaseInfo.version : "...";
    
    if (updateStatus === 'update-available') {
      const urgePulse = wave(pulsePhase * 0.1) * 0.5 + 0.5;
      ink(255 * urgePulse, 200, 100).write(`v${currentVer} -> v${latestVer} available`, { x: cx, y, center: "x" });
    } else if (updateStatus === 'up-to-date') {
      ink(100, 200, 150).write(`v${currentVer} (latest)`, { x: cx, y, center: "x" });
    } else {
      ink(100, 80, 140).write(`v${currentVer}`, { x: cx, y, center: "x" });
    }
  } else {
    const versionText = !releaseInfo.loaded ? "..." :
      releaseInfo.version ? `v${releaseInfo.version}` : "";
    ink(100, 80, 140).write(versionText, { x: cx, y, center: "x" });
  }
  y += spacing + 4;
  
  // Status line
  const detectPulse = wave(pulsePhase * 0.08) * 0.3 + 0.7;
  if (isElectron) {
    ink(100 * detectPulse, 200 * detectPulse, 255 * detectPulse);
    write("Running in Desktop App", { x: cx, y, center: "x" });
  } else {
    if (releaseInfo.urls[platform] || !releaseInfo.loaded) {
      ink(100 * detectPulse, 200 * detectPulse, 150 * detectPulse);
    } else {
      ink(220 * detectPulse, 170 * detectPulse, 90 * detectPulse);
    }
    write(statusLine(), { x: cx, y, center: "x" });
  }
  
  // Platform buttons
  buttons.forEach((b) => {
    const isPrimary = b.isPrimary;
    const isHover = hoverPlatform === b.name;
    const glow = wave(pulsePhase * 0.06) * 30;
    
    let fillColor, outlineColor, textColor, textBg;
    
    if (isPrimary && !isHover) {
      fillColor = [60 + glow, 140 + glow, 100 + glow];
      outlineColor = [100 + glow, 200, 150 + glow];
      textColor = [220, 255, 240];
      textBg = fillColor;
    } else if (isHover) {
      fillColor = [40, 120, 160];
      outlineColor = [80, 180, 220];
      textColor = [200, 240, 255];
      textBg = fillColor;
    } else {
      fillColor = [40, 30, 60];
      outlineColor = [80, 60, 120];
      textColor = [180, 160, 200];
      textBg = fillColor;
    }
    
    b.btn.paint($,
      [fillColor, outlineColor, textColor, textBg],
      [fillColor, outlineColor, textColor, textBg],
      [[30, 25, 40], [50, 40, 70], [100, 90, 120], [30, 25, 40]]
    );
  });
  
  // Footer
  const footY = screen.height - (isCompact ? 14 : 22);
  ink(60, 50, 80);
  if (isElectron && electronApp) {
    write(`Electron ${electronApp.electron || "?"}`, { x: cx, y: footY, center: "x" });
  } else {
    write("aesthetic.computer", { x: cx, y: footY, center: "x" });
  }
}

// 🎪 Act
function act({ event: e, jump, net: { web }, screen }) {
  // Track hover state
  hoverPlatform = null;
  
  buttons.forEach(b => {
    if (b.btn.btn.box?.contains(e.pointer)) {
      hoverPlatform = b.name;
    }
    
    b.btn.btn.act(e, () => web(releaseInfo.urls[b.name]));
  });
  
  // Escape to go back
  if (e.is("keyboard:down:escape")) jump("prompt");
  
  // Recreate buttons on resize
  if (e.is("reframed")) {
    createButtons(screen);
  }
}

// 🧮 Sim
function sim() {
  animFrame++;
  pulsePhase++;
}

export { boot, paint, act, sim };
export const system = "nopaint";
export const nohud = true;
