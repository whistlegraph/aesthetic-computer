import { scrollCamera } from './camera-wheel.mjs';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { createRequire } from 'node:module';
import { fileURLToPath } from 'node:url';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { _electron as electron } from 'playwright';
import { createRaxServer } from '../server.mjs';

const accounts = process.argv.includes('--accounts');
process.env.RAX_BOWL_WRIST = 'attached';
const server = createRaxServer({ guests: true,
  prefix: '/rax',
  ...(accounts
    ? {}
    : {
        verifyIdentity: async () => {
          throw Error('anonymous test');
        },
      }),
});
server.server.listen(0, '127.0.0.1');
await once(server.server, 'listening');
const profile = await mkdtemp(join(tmpdir(), 'rax-rig-test-'));
const env = {
  ...process.env,
  RAX_RIG_PROFILE: profile,
  RAX_CLIENTS: '2',
  RAX_URL: `http://127.0.0.1:${server.server.address().port}/rax/`,
};
delete env.ELECTRON_RUN_AS_NODE;
const executablePath = createRequire(
  new URL('../../ac-electron/package.json', import.meta.url),
)('electron');
const layoutOnly = process.argv.includes('--layout-only');
const linuxGPU = process.platform === 'linux' && process.env.RAX_XVFB === '1';
console.log('Starting the rig test…');
const app = await electron.launch({
  executablePath,
  timeout: 20000,
  args: [
    ...(linuxGPU ? [
      '--ozone-platform=x11', '--enable-unsafe-webgpu', '--ignore-gpu-blocklist',
      '--enable-gpu', '--enable-features=Vulkan', '--use-vulkan=native', '--use-angle=vulkan',
    ] : []),
    fileURLToPath(new URL('../../ac-electron/', import.meta.url)),
    '--rax-rig',
  ],
  env,
});
app.context().setDefaultTimeout(10000);
console.log('Electron connected.');
const watchdog = setTimeout(() => {
  console.error('Rig test exceeded 60 seconds.');
  app.process().kill('SIGKILL');
}, 60000);
const wait = async (test, label) => {
  const until = Date.now() + 15000;
  while (!(await test())) {
    if (Date.now() > until) throw Error(`Timed out: ${label}`);
    await delay(40);
  }
};
try {
  if (process.platform === 'linux') {
    const flags = await app.evaluate(({ app }) => app.commandLine.getSwitchValue('js-flags'));
    assert.ok(flags.split(/\s+/).includes('--maglev-filter=-drawRaxWorld'));
  }
  await wait(
    () =>
      app
        .context()
        .pages()
        .filter((p) => p.url().startsWith(env.RAX_URL)).length === 2,
    'two clients',
  );
  console.log('Two clients loaded.');
  const unordered = app
    .context()
    .pages()
    .filter((p) => p.url().startsWith(env.RAX_URL));
  await app.evaluate(({ BaseWindow }) =>
    Promise.all(
      BaseWindow.getAllWindows()[0].raxClients.map((v, i) =>
        v.webContents.executeJavaScript('window.rigTestIndex = ' + i),
      ),
    ),
  );
  const pages = [];
  for (const page of unordered)
    pages[await page.evaluate(() => window.rigTestIndex)] = page;
  const errors = [];
  for (const p of pages) {
    p.on('pageerror', (e) => errors.push(e.message));
    await p.waitForFunction(() => document.getElementById('game').raxStats);
    assert.equal(
      await p.evaluate(() => document.getElementById('game').dataset.engine),
      'webgpu',
    );
    // Keep the user's real pointer from steering this automated run.
    await p.evaluate(() =>
      document.addEventListener(
        'mousemove',
        (e) => {
          if (e.isTrusted) e.stopImmediatePropagation();
        },
        true,
      ),
    );
  }
  for (const page of pages)
    await page.evaluate(() => {
      window.rigKeys = [];
      window.rigLockReady = false;
      document.addEventListener('pointerlockchange', () => {
        window.rigLockReady = !!document.pointerLockElement;
        rigKeys.push(['lock', rigLockReady]);
      });
      for (const type of ['keydown', 'keyup'])
        document.addEventListener(type, (e) => rigKeys.push([type, e.code]));
      window.addEventListener('blur', () => rigKeys.push(['blur']));
    });
  console.log('Both clients rendered with WebGPU.');
  if (process.argv.includes('--accounts')) {
    for (const page of pages) {
      await page.waitForFunction(
        () => {
          const s = document.querySelector('#game').raxStats;
          return (
            s.members.length === 1 &&
            s.members.every((m) => m.handle && m.colors?.length) &&
            s.connection.samples > 0
          );
        },
        {},
        { timeout: 20000 },
      );
    }
    const state = await pages[0].evaluate(
      () => document.querySelector('#game').raxStats,
    );
    console.log(
      JSON.stringify({
        handles: state.members.map((m) => '@' + m.handle),
        ping: state.connection.label,
      }),
    );
    await pages[0].screenshot({ path: 'tmp/rax/room-handles-ping.png' });
  }
  // The client replaces the rig's query parameter with the room address.
  const [room, other] = await Promise.all(pages.map((p) => p.evaluate(() => window.rax.state().room)));
  assert.ok(room, 'the rig provided a room');
  assert.equal(other, room);
  // A renderer can present its first frame before the socket has joined.
  await wait(() => server.rooms.has(room), 'room created');
  const match = server.rooms.get(room).match;
  await wait(
    () => match.phase === (accounts ? 'waiting' : 'playing'),
    'player roles settled',
  );
  if (accounts) {
    const states = await Promise.all(
      pages.map((p) =>
        p.evaluate(() => document.querySelector('#game').raxStats),
      ),
    );
    assert.deepEqual(states.map((s) => s.role).sort(), ['player', 'spectator']);
    assert.equal(match.seats.filter(Boolean).length, 1);
    console.log('One handle, one avatar; second pane is freecam.');
    console.log(
      await pages[0].evaluate(() =>
        Array.from(navigator.getGamepads())
          .filter(Boolean)
          .map((p) => ({
            id: p.id,
            mapping: p.mapping,
            axes: p.axes.length,
            buttons: p.buttons.length,
          })),
      ),
    );
  }
  if (accounts && process.argv.includes('--controls')) {
    const primary =
      (await pages[0].evaluate(
        () => document.querySelector('#game').raxStats.role,
      )) === 'player'
        ? 0
        : 1;
    const watching = 1 - primary;
    await app.evaluate(async ({ app, BaseWindow }, index) => {
      const w = BaseWindow.getAllWindows()[0];
      app.focus({ steal: true });
      w.focus();
      await w.raxFocus(index);
    }, primary);
    await pages[primary].waitForFunction(() => document.hasFocus());
    const fake = async (page) =>
      page.evaluate(() => {
        window.testPad = {
          id: '8BitDo test input',
          index: 0,
          connected: true,
          mapping: 'standard',
          axes: [0, 0, 0, 0],
          buttons: Array.from({ length: 17 }, () => ({
            pressed: false,
            value: 0,
          })),
        };
        Object.defineProperty(navigator, 'getGamepads', {
          configurable: true,
          value: () => [window.testPad],
        });
      });
    await fake(pages[primary]);
    await delay(100);
    const player = match.seats.find(Boolean),
      x = player.player.x;
    await pages[primary].evaluate(() => (testPad.axes[0] = 0.8));
    await wait(() => Math.abs(player.player.x - x) > 0.3, 'gamepad movement');
    await pages[primary].evaluate(() => {
      testPad.axes[0] = 0;
      testPad.buttons[8].pressed = true;
    });
    await pages[watching].waitForFunction(() => document.hasFocus());
    await delay(250);
    await fake(pages[watching]);
    await delay(100);
    const old = await pages[watching].evaluate(
      () => document.querySelector('#game').raxStats.camera,
    );
    const settledX = player.player.x;
    await pages[watching].evaluate(() => {
      testPad.axes[1] = -1;
      testPad.buttons[5].pressed = true;
    });
    await pages[watching].waitForFunction((old) => {
      const c = document.querySelector('#game').raxStats.camera;
      return Math.hypot(c.x - old.x, c.y - old.y, c.z - old.z) > 0.3;
    }, old);
    assert.ok(
      Math.abs(player.player.x - settledX) < 0.05,
      'freecam cannot move the player',
    );
    await pages[watching].evaluate(() => {
      testPad.axes[1] = 0;
      testPad.buttons[5].pressed = false;
      testPad.buttons[9].pressed = true;
    });
    await wait(
      () =>
        app.evaluate(({ BaseWindow }) =>
          BaseWindow.getAllWindows()[0].isFullScreen() || BaseWindow.getAllWindows()[0].isSimpleFullScreen(),
        ),
      'controller fullscreen',
    );
    await delay(800);
    await pages[watching].screenshot({
      path: 'tmp/rax/spectator-handles.png',
    });
    await app.evaluate(({ BaseWindow }) => {
      BaseWindow.getAllWindows()[0].setFullScreen(false);
      BaseWindow.getAllWindows()[0].setSimpleFullScreen(false);
    });
    for (const page of pages)
      await page.evaluate(() => {
        delete navigator.getGamepads;
        delete window.testPad;
      });
    console.log(
      'Controller simulation passed: movement, pane switch, spectator flight, fullscreen.',
    );
  }
  if (!layoutOnly) {
    // The room also reserves empty seats for later arrivals.
    await wait(() => match.seats.filter(Boolean).length === 2, 'both players seated');
    const players = match.seats.filter(Boolean);
    const initial = players.map((s) => ({ ...s.player }));
    await app.evaluate(({ app, BaseWindow }) => {
      const w = BaseWindow.getAllWindows()[0];
      app.focus({ steal: true });
      w.focus();
      w.raxClients[0].webContents.focus();
    });
    console.log('Capturing left client.');
    await pages[0].waitForFunction(() => document.hasFocus());
    await pages[0].locator('#game').click();
    await pages[0].waitForFunction(() => window.rigLockReady);
    console.log('Left client captured.');
    await pages[0].keyboard.down('KeyD');
    await wait(
      () =>
        players.some((s, i) => Math.abs(s.player.x - initial[i].x) > 0.5),
      'left client movement',
    );
    await pages[0].keyboard.up('KeyD');
    const leftSeat = players.findIndex(
      (s, i) => Math.abs(s.player.x - initial[i].x) > 0.5,
    );
    assert.equal(
      players[1 - leftSeat].player.x,
      initial[1 - leftSeat].x,
      'input stays with the selected client',
    );
    await scrollCamera(pages[0]);
    await pages[0].keyboard.press('Escape');
    await pages[0].waitForFunction(() => !document.pointerLockElement);
    await app.evaluate(({ BaseWindow }) =>
      BaseWindow.getAllWindows()[0].raxFocus(1),
    );
    await pages[1].locator('#game').click();
    await pages[1].waitForFunction(() => window.rigLockReady);
    await pages[1].keyboard.down('KeyD');
    try {
      await wait(
        () =>
          Math.abs(
            players[1 - leftSeat].player.x - initial[1 - leftSeat].x,
          ) > 0.5,
        'right client movement',
      );
    } catch (error) {
      console.log(
        'Input trace',
        JSON.stringify({
          leftSeat,
          players: players.map((s) => ({ x: s.player.x, last: s.last })),
          pages: await Promise.all(
            pages.map((p) =>
              p.evaluate(() => ({
                keys: rigKeys,
                focus: document.hasFocus(),
                active: document.activeElement?.tagName,
                lock: !!document.pointerLockElement,
              })),
            ),
          ),
        }),
      );
      throw error;
    }
    await pages[1].keyboard.up('KeyD');
    await pages[1].keyboard.press('KeyG');
    await pages[1].waitForFunction(
      () => document.querySelector('#game').raxStats.promptOpen,
    );
    assert.equal(match.rockets.length, 0, 'opening the build prompt does not fire');
    await pages[1].keyboard.press('Escape');
  }
  const layout = await app.evaluate(({ BaseWindow }) => {
    const w = BaseWindow.getAllWindows()[0];
    w.setContentSize(1100, 650);
    return BaseWindow.getAllWindows().length;
  });
  assert.equal(layout, 1);
  await wait(async () => {
    const widths = await Promise.all(
      pages.map((p) => p.evaluate(() => innerWidth)),
    );
    return widths[0] + widths[1] === 1099;
  }, 'resized panes');
  await app.evaluate(({ BaseWindow }) =>
    BaseWindow.getAllWindows()[0].setSize(420, 300),
  );
  await wait(async () => {
    const widths = await Promise.all(
      pages.map((p) => p.evaluate(() => innerWidth)),
    );
    return widths[0] + widths[1] === 419;
  }, 'compact Slab tile');
  await mkdir(new URL('../../tmp/rax/', import.meta.url), { recursive: true });
  console.log('Both clients resized, including a compact Slab tile.');
  assert.deepEqual(errors, []);
  await app.evaluate(({ BaseWindow }) => BaseWindow.getAllWindows()[0].close());
  await wait(
    () => !server.rooms.has(room),
    'closing the rig disconnects both clients',
  );
  console.log(
    layoutOnly
      ? 'Rig layout passed: two WebGPU clients, same room, compact resize, clean disconnect.'
      : 'Rig passed: one window, two independent WebGPU clients, same room, pointer capture, isolated controls, camera switch, prompt, resize, clean disconnect.',
  );
} finally {
  clearTimeout(watchdog);
  const stop = setTimeout(() => app.process().kill('SIGKILL'), 3000);
  await app.close().catch(() => {});
  clearTimeout(stop);
  await server.close();
  await rm(profile, { recursive: true, force: true });
}
