import { chromium } from 'playwright';

// Stay off the desktop. On Linux a private Xvfb display can also give
// Chrome a hardware adapter when headless Chrome selects SwiftShader.
export function launchChrome() {
  const linux = process.platform === 'linux';
  const xvfb = linux && process.env.RAX_XVFB === '1';
  return chromium.launch({channel: 'chrome', headless: !xvfb,
    args: ['--enable-unsafe-webgpu', '--mute-audio', ...(linux ? ['--enable-gpu', '--ignore-gpu-blocklist'] : []),
      ...(xvfb ? ['--ozone-platform=x11'] : [])]});
}

// On a displayless Mac, Chrome 159 can exit when a tab is closed. Unload
// its scene now and let browser.close() dispose the tab at the end.
export function finishRenderPage(page) {
  return process.platform === 'darwin' ? page.goto('about:blank') : page.context().close();
}

export const importMap = `<script type="importmap">{"imports":{
  "/system/public/aesthetic.computer/lib/pmove.mjs":"./pmove.mjs",
  "/system/public/aesthetic.computer/lib/gamepad.mjs":"./gamepad.mjs",
  "/system/public/aesthetic.computer/lib/note-colors.mjs":"./note-colors.mjs"
}}</script>`;
