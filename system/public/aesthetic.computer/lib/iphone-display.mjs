// WKWebView in the installed app uses "Aesthetic" on both iPhone and iPad.
export function isIPhoneDisplay(ua, width, height) {
  return /iPhone|iPod/.test(ua) ||
    (ua === "Aesthetic" && Math.min(width, height) < 600);
}

export const iphoneDisplay = typeof window !== "undefined" &&
  isIPhoneDisplay(navigator.userAgent, screen.width, screen.height);
export const iphonePixelSize = 2; // CSS pixels per picture pixel

// The edge-to-edge native web view needs cover for WebKit to report the
// safe insets used by the AC frame and Rax HUD. Safari fits its own viewport.
if (iphoneDisplay && window === window.top) {
  const viewport = document.querySelector('meta[name="viewport"]');
  if (viewport) {
    const options = viewport.content.split(",").filter(item => !/^\s*viewport-fit\s*=/i.test(item));
    const fit = navigator.userAgent === "Aesthetic" ? "cover" : "contain";
    viewport.content = [...options, `viewport-fit=${fit}`].join(",");
  }
}
