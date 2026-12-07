// kpbj, 2026.02.01
// 📻 KPBJ.FM live stream player - Shadow Hills Community Radio
// Stream: https://stream.kpbj.fm/

/* #region 🏁 TODO
  - [ ] Test on mobile/iOS
  + Done
#endregion */

import {
  createRadioState,
  initBars,
  generateQRCode,
  updateBars,
  requestVisualizerData,
  handleStreamMessage,
  resetState,
  calcLayout,
  drawVisualizerBars,
  drawPlayButton,
  drawVolumeSlider,
  drawQRCode,
  drawTitle,
  drawWebsiteLink,
  drawStatus,
  fetchMetadata,
  shouldFetchMetadata,
  startPlayback,
  handleInteraction,
  syncRadioButtons,
  stopPlayback,
} from "../lib/radio.mjs";

// KPBJ Configuration
const CONFIG = {
  streamUrl: "/api/radio-live/kpbj",
  streamId: "kpbj-stream",
  metadataUrl: "/api/radio-now-playing?station=kpbj",
  qrUrl: "https://aesthetic.computer/kpbj",
  qrLabel: "aesthetic.computer/kpbj",
  websiteUrl: "https://kpbj.fm",
  websiteLabel: "kpbj.fm",
};

// KPBJ Theme - Sun Valley mountain/nature aesthetic
const THEME = {
  // Background - deep mountain blue
  bg: [20, 30, 45],
  
  // Title
  title: [255, 200, 140],
  titleText: "\\yellow\\K\\orange\\P\\yellow\\B\\orange\\J\\reset\\",
  subtitle: [160, 140, 120],
  subtitleText: "Shadow Hills Community Radio",
  
  // Visualizer bar color gradient (sunrise over mountains)
  barColor: (t) => ({
    r: Math.floor(200 + t * 55),
    g: Math.floor(100 + t * 100),
    b: Math.floor(60 + t * 80),
  }),
  baseLine: [80, 70, 60],
  
  // Button
  buttonBg: [60, 50, 40],
  buttonHover: [80, 70, 55],
  buttonOutline: [120, 100, 80],
  buttonHoverOutline: [160, 130, 100],
  buttonPressed: [30, 25, 20],
  buttonPressedOutline: [70, 60, 50],
  
  // Icon
  icon: [200, 170, 130],
  iconHover: [255, 220, 170],
  iconPressed: [150, 130, 100],
  
  // Spinner
  spinnerColor: (brightness) => ({
    r: Math.floor(100 + brightness * 155),
    g: Math.floor(80 + brightness * 120),
    b: Math.floor(40 + brightness * 90),
  }),
  
  // Volume slider
  volTrack: [60, 50, 40],
  volFill: [180, 130, 80],
  volFillHover: [220, 160, 100],
  volHandle: [200, 170, 130],
  volHandleHover: [255, 220, 170],
  volText: [120, 100, 80],
  
  // QR code
  qrFg: [220, 180, 140],
  qrBg: [35, 45, 60],
  qrOutline: [100, 90, 70],
  qrLabel: [160, 140, 120],
  
  // Status
  statusError: [255, 100, 100],
  statusLoading: [255, 200, 100],
  statusLive: [100, 255, 150],
  statusPaused: [150, 150, 150],
  trackText: [180, 160, 130],
  
  // Background logo
  logoBg: [30, 40, 55],
};

// ASCII art logo for background
const LOGO_ART = [
  "▄ •▄  ▄▄▄·▄▄▄▄·  ▐▄▄▄    ·▄▄▄• ▌ ▄ ·.",
  "█▌▄▌▪▐█ ▄█▐█ ▀█▪  ·██    ▐▄▄··██ ▐███▪",
  "▐▀▀▄· ██▀·▐█▀▀█▄▪▄ ██    ██▪ ▐█ ▌▐▌▐█·",
  "▐█.█▌▐█▪·•██▄▪▐█▐▌▐█▌    ██▌.██ ██▌▐█▌",
  "·▀  ▀.▀   ·▀▀▀▀  ▀▀▀•    ▀▀▀ ▀▀  █▪▀▀▀",
];

// State
let state;
let layout;

function boot({ send }) {
  state = createRadioState(CONFIG);
  initBars(state);
  generateQRCode(state);
  startPlayback(state, send);
  fetchMetadata(state);
}

function paint({ wipe, ink, screen, pen, help, box, line, write, send }) {
  // Background
  wipe(...THEME.bg);
  
  // Draw ASCII logo in background (centered, subtle)
  drawBackgroundLogo({ ink, write }, screen);
  
  // Calculate layout (pass qrCells for accurate sizing)
  layout = calcLayout(screen, THEME, state.qrCells);
  
  syncRadioButtons(state, layout, send);

  // Create drawing context
  const ctx = { ink, box, line, write };
  
  // Draw components
  drawVisualizerBars(ctx, state, THEME, layout);
  drawTitle(ctx, THEME, layout);
  drawPlayButton(ctx, state, THEME, layout, pen, help);
  drawVolumeSlider(ctx, state, THEME, layout, pen);
  drawQRCode(ctx, state, THEME, layout);
  drawWebsiteLink(ctx, state, THEME, layout);
  drawStatus(ctx, state, THEME, layout, help);
}

function sim({ num: { lerp }, send }) {
  state.globalSend = send;
  
  // Request visualizer data (only when playing)
  requestVisualizerData(state, send);
  
  // Update bars
  updateBars(state, { lerp });
  
  if (shouldFetchMetadata(state)) fetchMetadata(state);
}

// Draw ASCII art logo in background
function drawBackgroundLogo(ctx, screen) {
  const { ink, write } = ctx;
  const isSmall = screen.width < 180 || screen.height < 200;
  const isTiny = screen.width < 120 || screen.height < 150;
  
  // Skip logo on very small screens
  if (isTiny) return;
  
  const lineHeight = isSmall ? 8 : 10;
  const logoHeight = LOGO_ART.length * lineHeight;
  
  // Center the logo vertically, offset up a bit
  const startY = Math.floor((screen.height - logoHeight) / 2) - (isSmall ? 10 : 20);
  
  // Draw each line centered
  ink(...THEME.logoBg);
  for (let i = 0; i < LOGO_ART.length; i++) {
    write(LOGO_ART[i], { center: "x", y: startY + i * lineHeight }, undefined, undefined, false, "MatrixChunky8");
  }
}

function act({ event: e, jump, screen, num: { clamp }, send }) {
  state.globalSend = send;
  
  // Recalculate layout for interaction
  layout = calcLayout(screen, THEME, state.qrCells);
  
  // Handle interactions
  handleInteraction(state, e, layout, clamp, send);
  
  // Escape to exit
  if (e.is("keyboard:down:escape")) {
    stopPlayback(state, send);
    jump("prompt");
  }
}

function receive({ type, content }) {
  handleStreamMessage(state, { type, content });
}

function leave({ send }) {
  resetState(state, send);
}

function meta() {
  return {
    title: "KPBJ",
    desc: "Listen to KPBJ.FM - Shadow Hills Community Radio",
  };
}

export { boot, paint, sim, act, receive, leave, meta };
