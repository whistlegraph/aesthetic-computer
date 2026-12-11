// WKWebView in the installed app uses "Aesthetic" on both iPhone and iPad.
export function isIPhoneDisplay(ua, width, height) {
  return /iPhone|iPod/.test(ua) ||
    (ua === "Aesthetic" && Math.min(width, height) < 600);
}

export const iphoneDisplay = typeof window !== "undefined" &&
  isIPhoneDisplay(navigator.userAgent, screen.width, screen.height);
export const iphonePixelSize = 3; // CSS pixels per picture pixel

// Let WebKit fit the viewport around the notch and home indicator in either
// orientation. The app also reads this directive before choosing its viewport.
if (iphoneDisplay && window === window.top) {
  const viewport = document.querySelector('meta[name="viewport"]');
  if (viewport) {
    const options = viewport.content.split(",").filter(item => !/^\s*viewport-fit\s*=/i.test(item));
    viewport.content = [...options, "viewport-fit=contain"].join(",");
  }
}
