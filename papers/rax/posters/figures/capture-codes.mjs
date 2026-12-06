// The published $code objects, each drawn alone by aesthetic.computer.
//   node papers/rax/posters/figures/capture-codes.mjs <out-dir> mq3 6oj te7
import { existsSync } from 'node:fs';
import { mkdir } from 'node:fs/promises';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
const [out, ...codes] = process.argv.slice(2);
await mkdir(out, { recursive: true });
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu', '--mute-audio'] });
try {
  for (const code of codes) {
    const page = await browser.newPage({ viewport: { width: 900, height: 600 }, deviceScaleFactor: 2 });
    await page.goto('https://aesthetic.computer/$' + code, { waitUntil: 'domcontentloaded' });
    await delay(Number(process.env.WAIT || 7000));
    for (let n = 0; n < Number(process.env.FRAMES || 1); n++) {
      await page.screenshot({ path: join(out, code + '-' + n + '.png') });
      await delay(Number(process.env.STEP || 800));
    }
    await page.close();
  }
} finally { await browser.close(); }
