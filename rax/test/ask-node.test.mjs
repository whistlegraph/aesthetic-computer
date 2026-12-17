import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import test from 'node:test';

test('an ask can import the real view and exit without a browser window', () => {
  // A leaked GPU startup channel hangs after the last assertion.
  const output = execFileSync(process.execPath, [
    '--import', './bin/ask-node.mjs', '--input-type=module', '-e', `
      import assert from 'node:assert/strict';
      import { createView } from './view.mjs';
      assert.equal(typeof createView, 'function');
      const badge = await import('./ac/lib/release-badge.mjs?v=check');
      assert.equal(badge, await import('../system/public/aesthetic.computer/lib/release-badge.mjs?v=check'));
      await assert.rejects(import('./engine/missing.mjs'), {code: 'ERR_MODULE_NOT_FOUND'});
      console.log('loaded');
    `,
  ], { cwd: new URL('../', import.meta.url), timeout: 10000, encoding: 'utf8' });
  assert.equal(output.trim(), 'loaded');
});
