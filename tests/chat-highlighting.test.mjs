import test from "node:test";
import assert from "node:assert/strict";
import { applyColorCodes, defaultColorTheme, getElementAction, parseMessageElements } from "../system/public/aesthetic.computer/lib/chat-highlighting.mjs";

test("bare sack addresses get the piece-link color and open their own sack", () => {
  const message = "@reader sack~cl2 (sack~9ty).";
  const elements = parseMessageElements(message);
  const links = elements.filter(el => el.jumpTo);
  assert.deepEqual(links.map(el => el.text), ["sack~cl2", "sack~9ty"]);
  const colored = applyColorCodes(message, elements, defaultColorTheme);
  for (const el of links) {
    assert.equal(message.slice(el.start, el.end), el.text);
    assert.ok(colored.includes("\\cyan\\" + el.text + "\\"));
    assert.equal(getElementAction(el, message, elements).jumpTarget, el.text);
  }
});

test("URLs and quoted commands keep their own highlighting", () => {
  for (const message of [
    "https://aesthetic.computer/sack~cl2", "'open sack~cl2 now'",
    "@sack~cl2", "sack~", "sack~abcdefghijkl3", "sack~cl2/file", "sack~cl2.txt",
  ]) {
    assert.equal(parseMessageElements(message).some(el => el.jumpTo), false, message);
  }
});
