import test from 'node:test';
import assert from 'node:assert/strict';
import { typedChatText } from '../hud.mjs';

test('typed Aesel requests get the missing space without changing case or request text', () => {
  assert.equal(typedChatText('aeselmaybe add rain'), 'aesel maybe add rain');
  assert.equal(typedChatText('AeselCan you build a ramp?'), 'Aesel Can you build a ramp?');
  assert.equal(typedChatText('aeselplease  add lights!'), 'aesel please  add lights!');
});

test('only whole request openers with following text are repaired', () => {
  for (const text of [
    'aeselcanary fly', 'aeselmaybes add rain', 'aeselpleased to meet you',
    'aeselcan2 build', 'aeselplease_now build', 'myaeselcan you help',
    'say aeselmaybe add rain', 'aeselmaybe', 'aeselcan   ', 'aeselplease',
    'aesel can you help?', 'aesel login', '/voice on', 'take 89', '',
  ]) assert.equal(typedChatText(text), text);
});
