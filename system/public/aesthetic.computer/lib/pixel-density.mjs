import { iphoneDisplay, iphonePixelSize } from "./iphone-display.mjs";
import { AestheticIOSApp, Desktop, iPadAsMac } from "./platform.mjs";

// CSS pixels per logical pixel, before rounding to the display's pixel grid.
export function defaultPixelDensity() {
  if (iphoneDisplay) return iphonePixelSize;
  if (window.acElectron) return window.acElectron.platform === "linux" ? 2 : 1;
  return Desktop && !iPadAsMac && !AestheticIOSApp ? 1 : 2;
}

// Browser zoom belongs to this tab. Only a dedicated display keeps it across visits.
export function savedPixelDensity(persistent = false) {
  try {
    const value = parseFloat((persistent ? localStorage : sessionStorage).getItem("ac-density"));
    if (Number.isFinite(value) && value > 0) return value;
  } catch {}
  return null;
}

export function savePixelDensity(value, persistent = false) {
  try {
    const storage = persistent ? localStorage : sessionStorage;
    if (value === null) storage.removeItem("ac-density");
    else if (Number.isFinite(value) && value > 0) storage.setItem("ac-density", String(value));
  } catch {}
}
