import test from "node:test";
import assert from "node:assert/strict";
import { halt } from "../public/aesthetic.computer/disks/prompt.mjs";
import { boot } from "../public/aesthetic.computer/disks/aesel.mjs";

async function run(t, text, iframe = false) {
  const links = [];
  t.mock.method(globalThis, "fetch", async () => Response.json({}));
  const handled = await halt({
    text: { capitalize: word => word },
    system: { prompt: { input: { text } } },
    net: { iframe },
    store: {},
    jump: url => links.push(url),
    send(message) {
      if (message.type === "post-to-parent") links.push(message.content);
    },
    load: () => assert.fail("Aesel should open externally"),
  }, text);
  assert.equal(handled, true);
  return links;
}

for (const command of ["aesel", "Aesel", "aesel:hd", "aesel~tui", "aesel hello", "cli", "terminal"]) {
  test(`${command} opens only the Aesel site`, async t => {
    assert.deepEqual(await run(t, command), ["out:https://aesel.app"]);
  });
}

test("embedded Aesel links open through the parent", async t => {
  assert.deepEqual(await run(t, "aesel", true), [
    { type: "openExternal", url: "https://aesel.app" },
  ]);
});

test("legacy piece jumps forward to the prompt without passing user text", () => {
  const jumps = [];
  boot({ params: ["hello"], colon: ["hd"], jump: url => jumps.push(url) });
  assert.deepEqual(jumps, ["prompt~aesel~!autorun"]);
});
