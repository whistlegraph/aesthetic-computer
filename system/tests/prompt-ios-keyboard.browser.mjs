// Run against a deployed or local prompt with AC_TEST_ORIGIN=https://... .
import assert from "node:assert/strict";
import { devices, webkit } from "playwright";

const browser = await webkit.launch();
try {
  for (const userAgent of ["Aesthetic", devices["iPhone 13"].userAgent]) {
    const page = await browser.newPage({ ...devices["iPhone 13"], userAgent });
    try {
      await page.goto(new URL("/prompt", process.env.AC_TEST_ORIGIN || "https://aesthetic.computer").href,
        { waitUntil: "domcontentloaded" });
      await page.waitForFunction(() => window.acGetState?.()?.piece === "prompt" &&
        document.getElementById("aesthetic-computer")?.style.maskImage);
      await page.evaluate(() => {
        const input = document.getElementById("software-keyboard-input");
        window.keyboardTransitions = [];
        for (const event of ["focus", "blur"]) input.addEventListener(event, () => window.keyboardTransitions.push(event));
      });
      for (let i = 0; i < 6; i++) {
        const open = i % 2 === 0;
        await page.touchscreen.tap(80, 170);
        await page.waitForFunction(open => {
          const editing = document.activeElement?.id === "software-keyboard-input";
          const curl = !!document.getElementById("aesthetic-computer")?.style.maskImage;
          return editing === open && curl !== open;
        }, open, { timeout: 3000 });
        // Let the worker handle the release from the same tap.
        await page.waitForTimeout(120);
        assert.equal(await page.evaluate(() => document.activeElement?.id === "software-keyboard-input"), open);
      }
      assert.deepEqual(await page.evaluate(() => window.keyboardTransitions), ["focus", "blur", "focus", "blur", "focus", "blur"]);
    } finally { await page.close(); }
  }
} finally { await browser.close(); }
