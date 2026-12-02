// node --test ants/mail-mcp/compose.test.mjs
import { test } from "node:test";
import assert from "node:assert/strict";
import { markupToText, textToHtml } from "./compose.mjs";

test("a labelled link reads as its label in HTML and keeps its address in text", () => {
  const body = "my handle is [@whistlegraph](https://instagram.com/Whistlegraph).";
  assert.equal(
    textToHtml(body),
    '<p style="margin:0 0 1em 0;">my handle is <a href="https://instagram.com/Whistlegraph">@whistlegraph</a>.</p>',
  );
  assert.equal(markupToText(body), "my handle is @whistlegraph (https://instagram.com/Whistlegraph).");
});

test("bare URLs still link themselves, full stop outside", () => {
  assert.match(textToHtml("see https://x.y/z."), /<a href="https:\/\/x\.y\/z">https:\/\/x\.y\/z<\/a>\./);
  assert.equal(markupToText("see https://x.y/z."), "see https://x.y/z.");
});

test("bold, italic and code", () => {
  const html = textToHtml("**bold move**, *really*, `npm run ac`");
  assert.match(html, /<strong>bold move<\/strong>, <em>really<\/em>, <code [^>]*>npm run ac<\/code>/);
  assert.equal(markupToText("**bold move**, *really*, `npm run ac`"), "bold move, really, `npm run ac`");
});

test("asterisks that are not emphasis stay as typed", () => {
  const body = "2 * 3 * 4 and a*b*c and **not closed";
  assert.equal(textToHtml(body), `<p style="margin:0 0 1em 0;">${body}</p>`);
  assert.equal(markupToText(body), body);
});

test("emphasis inside a label, links inside lists", () => {
  assert.match(
    textToHtml("[**loud** label](https://a.b/C?d=1&e=2)"),
    /<a href="https:\/\/a\.b\/C\?d=1&amp;e=2"><strong>loud<\/strong> label<\/a>/,
  );
  assert.match(textToHtml("- one [a](https://a.b)\n- two"), /<ul[^>]*><li>one <a href="https:\/\/a\.b">a<\/a><\/li><li>two<\/li><\/ul>/);
});

test("a label that is its own address is not doubled in text", () => {
  assert.equal(markupToText("[https://a.b/c](https://a.b/c)"), "https://a.b/c");
});

test("nothing but http, https and mailto becomes a link, and markup cannot inject", () => {
  const html = textToHtml('<script>x</script> [x](javascript:alert(1)) [q](https://a.b/"onmouseover=1)');
  assert.ok(!html.includes("<script>"));
  assert.ok(!html.includes('href="javascript:'));
  assert.ok(!/href="[^"]*"onmouseover/.test(html));
  assert.ok(html.includes('href="https://a.b/&quot;onmouseover=1"'));
});

test("coloured text and badges render, and read as plain words in text", () => {
  const html = textToHtml("a {pink|pink word} and {{green|4.19M listeners}}");
  assert.match(html, /<span style="color:#B44887;">pink word<\/span>/);
  assert.match(html, /border-radius:10px;[^>]*>.*<strong>4\.19M<\/strong> listeners<\/span>/);
  assert.equal(markupToText("a {pink|pink word} and {{green|4.19M listeners}}"), "a pink word and 4.19M listeners");
});

test("hex colours are allowed, other colour strings are not", () => {
  assert.match(textToHtml("{#ff0088|hot}"), /color:#ff0088;/);
  const bad = textToHtml('{red;background:url(x)|nope}');
  assert.ok(!bad.includes("<span"));
});

test("favicon links carry the site icon and keep the address in text", () => {
  const html = textToHtml("@[nin.com](https://www.nin.com/)");
  assert.match(html, /<a href="https:\/\/www\.nin\.com\/" style="white-space:nowrap;"><img src="https:\/\/www\.google\.com\/s2\/favicons\?domain=www\.nin\.com&amp;sz=32"[^>]*>nin\.com<\/a>/);
  assert.equal(markupToText("@[nin.com](https://www.nin.com/)"), "nin.com (https://www.nin.com/)");
});

test("tables, headings, rules and callouts", () => {
  const html = textToHtml("## Steps\n\n| When | What |\n|---|---|\n| Dec | build |\n\n---\n\n!> note this");
  assert.match(html, /<h3[^>]*>Steps<\/h3>/);
  assert.match(html, /<table[^>]*><tr><th[^>]*>When<\/th><th[^>]*>What<\/th><\/tr><tr><td[^>]*>Dec<\/td><td[^>]*>build<\/td><\/tr><\/table>/);
  assert.match(html, /<hr /);
  assert.match(html, /<div style="[^"]*border-left:4px solid #B44887[^"]*">note this<\/div>/);
  const text = markupToText("## Steps\n| When | What |\n|---|---|\n| Dec | build |\n!> note this");
  assert.equal(text, "Steps\n| When | What |\n| Dec | build |\nnote this");
});

test("colour markup inside a table cell is not split on its pipe", () => {
  const html = textToHtml("| # | What |\n|---|---|\n| 1 | {red|**Kit**} |");
  assert.match(html, /<td[^>]*>1<\/td><td[^>]*><span style="color:#C8323C;"><strong>Kit<\/strong><\/span><\/td><\/tr>/);
});

test("a +++ line moves the rest below the sign-off", async () => {
  const { textToHtml, wrapHtml, splitAfterSignature, markupToText } = await import("./compose.mjs");
  const body = "Hello.\n\n+++\n\n## Documents\n\n| **Quote** | one page |";
  const html = wrapHtml(textToHtml(body), { html: "<p>SIG</p>", darkCss: "" });
  const sig = html.indexOf("SIG"), docs = html.indexOf("Documents"), hello = html.indexOf("Hello.");
  assert.ok(hello < sig && sig < docs, "body, then signature, then the after part");
  assert.ok(!html.includes("after-signature"));
  const [main, after] = splitAfterSignature(body);
  assert.equal(main.trim(), "Hello.");
  assert.match(after, /Documents/);
  assert.ok(!markupToText(body).includes("+++"));
});
