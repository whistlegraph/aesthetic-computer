import test from "node:test";
import assert from "node:assert/strict";
import { commandDescriptions } from "../public/aesthetic.computer/lib/prompt-commands.mjs";

test("aesel describes reviewed patch downloads and retains existing examples", () => {
  const description = commandDescriptions.aesel;
  assert.match(description, /aesel <request>/);
  assert.match(description, /aesel rax <request>/);
  assert.match(description, /aesel status/);
  assert.match(description, /Download a reviewed patch with aesel patch ID/);
});
