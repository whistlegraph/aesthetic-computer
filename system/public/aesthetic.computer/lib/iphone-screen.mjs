// WKWebView in the installed app uses "Aesthetic" on both iPhone and iPad.
export function isIPhoneDisplay(ua, width, height) {
  return /iPhone|iPod/.test(ua) ||
    (ua === "Aesthetic" && Math.min(width, height) < 600);
}

export const iphoneDisplay = typeof window !== "undefined" &&
  isIPhoneDisplay(navigator.userAgent, screen.width, screen.height);
