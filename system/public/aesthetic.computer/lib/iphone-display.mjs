import { iphoneDisplay } from "./iphone-screen.mjs";
export { iphoneDisplay, isIPhoneDisplay } from "./iphone-screen.mjs";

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
