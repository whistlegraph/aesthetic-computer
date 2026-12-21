import assert from "node:assert/strict";
import test from "node:test";
import { halt } from "../public/aesthetic.computer/disks/prompt.mjs";
import { TextInput } from "../public/aesthetic.computer/lib/type.mjs";
import { prompt_boot } from "../public/aesthetic.computer/systems/prompt-system.mjs";

test("submitting a Rax command leaves the prompt blank and the command in history", async t => {
  t.mock.method(globalThis, "fetch", async () => Response.json({}));
  const messages = [];
  const api = {
    slug: "prompt", system: {}, screen: { width: 240 },
    typeface: { data: "font_1", blockWidth: 6, blockHeight: 8 },
    ui: { TextInput, TextButton: class { btn = { act() {}, removeFromDom() {} }; } },
    store: { persist() {}, async retrieve(key) { return this[key]; } },
    text: { capitalize: s => s }, sound: { synth() {} },
    needsPaint() {}, act() {}, leaving: () => false,
    send: message => messages.push(message),
  };
  await prompt_boot(api, {}, undefined, halt);
  const { input } = api.system.prompt;
  const act = (name, data) => input.act({ ...api, event: { is: s => s === name, ...data } });
  for (const [command, room] of [
    ["rax", undefined], ["rax plaza", "plaza"], ["botbop", "botbop"], ["origin", "origin"],
    ["rax tramp berz", "tramp:berz"], ["rax tramp $bop", "tramp:bop"], ["rax tramp:roz", "tramp:roz"],
  ]) {
    await act("keyboard:open");
    await act("prompt:text:replace", { text: command, cursor: command.length });
    messages.length = 0;
    await act("keyboard:down", { key: "Enter" });

    assert.equal(input.text, "");
    assert.equal(input.runnable, false);
    const open = messages.findIndex(m => m.type === "rax:sheet" && m.content.action === "show");
    assert.ok(open >= 0);
    assert.equal(messages[open].content.value, room);
    assert.ok(messages.slice(0, open).some(m => m.type === "keyboard:text:replace" && m.content.text === ""));

    // The sheet returns to the same editor. Focusing it must not revive the draft.
    input.canType = false;
    await act("keyboard:open");
    assert.equal(input.text, "");
    await act("keyboard:down", { key: "ArrowUp" });
    assert.equal(input.text, command);
    await act("keyboard:down", { key: "ArrowDown" });
    assert.equal(input.text, "");
  }
});
