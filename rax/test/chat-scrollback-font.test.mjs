import test from 'node:test';
import assert from 'node:assert/strict';
import { scrollbackLayout } from '../hud.mjs';
import { chatLayout } from '../chat-label.mjs';
import { ChatScroll } from '../chat-scroll.mjs';

const layout = scrollbackLayout(chatLayout);
const receivedAt = new Date(2026, 0, 2, 9, 5, 3).getTime();

test('roomy scrollback uses regular message glyphs beside the original timed label', () => {
  const line = { name: 'Bo', receivedAt, text: 'hi there 🛹' };
  const scroll = new ChatScroll();
  scroll.push(line, true);
  const page = scroll.page(48, 4, layout);
  assert.equal(page.length, 1);
  const shown = page[0].layout;
  assert.equal(shown.stamp, '09:05:03');
  assert.equal(shown.label.pitch, 1);
  assert.equal(shown.pitch, 6);
  assert.equal(shown.indent * shown.pitch, shown.label.indent);
  assert.deepEqual(shown.rows, chatLayout({ ...line, receivedAt: undefined }, 48).rows);
  assert.deepEqual(shown.rows[0].map(word => word.index), [0, 1, 2]);
  assert.equal(line.receivedAt, receivedAt);
  assert.equal(scroll.page(48, 4, layout), page);
});

test('scrollback keeps compact text when full size would crowd the label or add rows', () => {
  const line = { name: 'Bo', receivedAt, text: 'i'.repeat(60) };
  const compact = chatLayout(line, 24);
  const full = chatLayout({ ...line, receivedAt: undefined }, 24);
  assert.ok(full.rows.length > compact.rows.length || full.rows.some(row =>
    row.some(word => compact.indent + (word.offset + word.width) * 6 > 24 * 6)));
  assert.equal(layout(line, 24), compact);
  const untimed = { name: 'Bo', text: 'hello' };
  assert.equal(layout(untimed, 24), chatLayout(untimed, 24));
});
