import assert from "node:assert/strict";
import test from "node:test";
import { build, compile, itemList, render } from "./build.mjs";
import { boot } from "../../system/public/aesthetic.computer/disks/collection.mjs";

const drawings = [{
  id: 7, title: "Drawing", source: "https://example.org/d/7",
  medium: "https://example.org/d/7/medium_a.jpg", max: "https://example.org/d/7/scan.jpg",
}];
const papers = [{ kind: "paper", id: "line", title: "Line", url: "https://example.org/line.pdf" }];
const art = { drawing: 7, alt: "A line on a yellow square." };
const article = { article: "https://example.org/reading", title: "Reading", by: "A. Reader" };
const list = (...groups) => ({ title: "Marks", by: "@artist", groups: groups.map(items => ({items})) });
const make = sources => compile(sources, drawings, papers);

test("order is explicit across groups, and a work may have different positions in different lists", () => {
  const { collections, membership } = make({
    marks: list([art, { paper: "line" }], [article]),
    more: list([article, art]),
  });
  assert.deepEqual(membership["drawing:7"], [
    { collection: "marks", group: 1, position: 1 },
    { collection: "more", group: 1, position: 2 },
  ]);
  assert.deepEqual(membership["article:https://example.org/reading"][0], {collection: "marks", group: 2, position: 3});
  const data = itemList(collections[0]);
  assert.deepEqual(data.itemListElement.map(i => [i.position, i.name]), [[1,"Drawing"], [2,"Line"], [3,"Reading"]]);
  const html = render(collections[0]);
  assert.match(html, /start="3"/);
  assert.match(html, /A\. Reader/);
  assert.match(html, /href="https:\/\/example.org\/d\/7\/scan.jpg"/);
  assert.match(html, /id="drawing-7"/);
});

test("optional drawing credits and process videos stay beside the work", () => {
  const video = "https://example.org/watch?v=123&t=120";
  const { collections, membership } = make({ marks: list([{ ...art, by: "A. & B.", video }]) });
  const html = render(collections[0]);
  assert.match(html, /<small>A\. &amp; B\.<\/small>/);
  assert.match(html, /href="https:\/\/example\.org\/watch\?v=123&amp;t=120"/);
  assert.equal(itemList(collections[0]).numberOfItems, 1);
  assert.deepEqual(Object.keys(membership), ["drawing:7"]);
  assert.throws(() => make({ marks: list([{ ...art, video: "javascript:alert(1)" }]) }));
  assert.throws(() => make({ marks: list([art, { ...article, article: drawings[0].source }]) }));
});

test("editing a list preserves its address and never rewrites the work", () => {
  const original = list([art, article]);
  const updated = { ...list([article, art]), title: "New name", sack: "Ab9" };
  const a = make({ marks: original });
  const b = make({ marks: updated });
  assert.equal(a.collections[0].url,b.collections[0].url);
  assert.equal(b.membership["drawing:7"][0].position,2);
  assert.equal(b.collections[0].groups[0].items[1].url,drawings[0].source);
  assert.match(render(b.collections[0]), /aesthetic\.computer\/sack~Ab9/);
  assert.doesNotMatch(render(a.collections[0]), /sack~/);
});

test("fail before publishing malformed, ambiguous, empty or unresolvable lists", () => {
  for (const bad of [
    list(), list([]), list([art,art]), list([{ drawing: 11 }]), list([{ drawing: 7 }]),
    list([{ paper: "unknown" }]), list([{ ...art, paper: "line" }]),
    list([{ article: "https://example.org", title: "Missing attribution" }]),
    list([{ ...article, article: "javascript:confirm(1)" }]),
    list([{ ...article, article: "https://me:password@example.org/" }]),
    { ...list([art]), by: "@artist/bad" }, { ...list([art]), sack: "bad/code" },
  ]) assert.throws(() => make({ marks: bad }));
  assert.throws(() => make({ "../": list([art]) }));
});

test("article text cannot inject markup or close the JSON-LD block", () => {
  const text = '</script><img src="x"> & reader';
  const { collections } = make({ read: list([{ ...article, title: text }]) });
  const html = render(collections[0]);
  assert.doesNotMatch(html, /<img src="x">/);
  const embedded = JSON.parse(html.match(/<script type="application\/ld\+json">(.*?)<\/script>/)[1]);
  assert.equal(embedded.itemListElement[0].name, text);
});

test("the AC prompt resolves a collection or safely falls back to its index", () => {
  const home = "https://papers.aesthetic.computer/platter/collections/";
  for (const [params, suffix] of [[[], ""], [["Green"],"green/"], [["no-painting"],"no-painting/"], [[".."],""], [["a","b"],""], [["https://example.com"],""]]) {
    const jumps = [];
    boot({ params, jump: url => jumps.push(url) });
    assert.deepEqual(jumps,[home+suffix]);
  }
});

test("checked-in pages and reverse index match the catalog and the ordered sources", () => build({ check: true }));
