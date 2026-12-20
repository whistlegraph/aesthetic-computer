import { test } from "node:test";
import assert from "node:assert/strict";
import { filter, filterPlainText, isSensitiveUrl } from "./filter.mjs";

test("spellings, mentions, joined letters and lookalikes are masked at their original positions", () => {
  for (const word of [
    "PhAg0T", "pH4Gg07", "p.h.a.g.0.t", "ph_4.gg_07", "f@99ot", "phaaaggg000ttt",
    "phaggg", "ph4q07", "phag1t", "ph ag 0ts", "phag 0tt", "𝚗𝚒𝚐𝚐𝚎𝚛",
    "f a g g o t", "p h @ 6 0 7", "f_a_g", "p\u200bhаg0t", "ｐｈａｇ０ｔ", "𝖕𝖍𝖆𝖌𝖔𝖙",
    "n166er", "n.1.g.g.3.r", "n i g g a", "f.u.c.k", "b_i_t_c_h", "s h i t",
  ]) {
    const mask = word.replace(/\S/g, "_");
    assert.equal(filterPlainText(word), mask, word);
    assert.equal(filter("🍋 " + word + "\tnext"), "🍋 " + mask + "\tnext", word);
  }
  assert.equal(filter("up Ph4g07 and if f a g g o t"), "up ______ and if _ _ _ _ _ _");
  assert.equal(filter("hi @faggot and @Ph4g07"), "hi @______ and @______");
  assert.equal(filter("hello fuck there"), "hello ____ there");
  assert.equal(filter("bad: Ph4g07\nhello n1gg3r"), "bad: ______\nhello ______");
});

test("ordinary words, names and neighboring words survive normalization", () => {
  for (const text of [
    "Scunthorpe", "Phage", "phagocyte", "phagotroph", "phagotherapy", "phagotype",
    "Nigeria", "Niger", "sniggered", "spaghetti", "sarcophagus", "classical", "rapper", "arse",
    "contrafagotto", "FAQ", "FAQs", "esophagitis", "esophagotomy", "phageTherapy",
    "finish it", "this hit", "of a game", "of a goat", "Glass_Art", "dawn.42", "@alice",
    "🙂 🌈 привет 世界", "a quick round of Rax", "try 'starfield' and #Lv2",
  ]) {
    assert.equal(filterPlainText(text), text);
    assert.equal(filter(text), text);
  }
});

test("only ordinary AC chat links get link handling, never names or voice", () => {
  const link = "https://example.com/fuck";
  const text = "\u0000URL\u00000\u0000URL\u0000 " + link + " www.example.org/path";
  assert.equal(filter(text), text);
  assert.equal(isSensitiveUrl(link), true);
  assert.equal(filterPlainText(link), "https://example.com/____");
  assert.equal(filter("www.Ph4g07"), "www.______");
  assert.equal(filter("hi @www.ph4g07.org"), "hi @www.__________");
  const disguised = "https://example.com/p.h.4.g.0.t";
  assert.equal(isSensitiveUrl(disguised), true);
  assert.equal(filter(disguised), "_".repeat(disguised.length));
});
