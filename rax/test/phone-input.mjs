import { devices } from 'playwright';

// hasTouch by itself is a touch-capable desktop. Keep each test's own
// viewport, scale and camera while identifying a real mobile browser.
export const phoneInput = { hasTouch: true, userAgent: devices['Pixel 7'].userAgent };
