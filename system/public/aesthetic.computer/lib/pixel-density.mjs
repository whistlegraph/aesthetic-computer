import { iphonePixelSize } from "./iphone-display.mjs";

// Both sites and the app shells start at the phone's pixel size.
export function defaultPixelDensity() {
  return iphonePixelSize;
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
