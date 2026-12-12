import test from "node:test";
import assert from "node:assert/strict";
import { ChatMedia, decodePNG, decodePPM, fitPixels, halfBlockRows, hotlinks, paintingImage } from "../src/chat-media.mjs";
import { encodePNG, samplePNG } from "./png-fixture.mjs";

const AC = "https://aesthetic.computer";
const brief = (text) => hotlinks(text).map((link) => `${link.type}:${link.text}`);

test("a message is read the way the web chat reads it: handles, addresses, prompts and codes, each with an address", () => {
  const links = hotlinks("hej @jeffrey see #k3d and $abc, try 'wand' or '>line' or '#WDv' then www.youtube.com/watch?v=dQw4w9WgXcQ.");
  assert.deepEqual(links.map((link) => [link.type, link.text, link.url.replace(AC, "")]), [
    ["handle", "@jeffrey", "/@jeffrey"],
    ["painting", "#k3d", "/painting#k3d"],
    ["kidlisp", "$abc", "/$abc"],
    ["prompt", "'wand'", "/wand"],
    ["prompt", "'>line'", "/prompt~line"],
    ["prompt", "'#WDv'", "/painting#WDv"],
    ["youtube", "www.youtube.com/watch?v=dQw4w9WgXcQ", "https://www.youtube.com/watch?v=dQw4w9WgXcQ"],
  ]);
  assert.equal(links[1].media, paintingImage("k3d"));
  assert.equal(links[5].media, paintingImage("WDv"));
  assert.equal(links[0].media, undefined);
  for (let i = 1; i < links.length; i++) assert.ok(links[i].start >= links[i - 1].end, "links never overlap");
});

test("pictures, mail, clocks, tapes and the radio are found; words that only look like them are left alone", () => {
  assert.deepEqual(brief("https://example.com/a.png, mail me@x.io, *lac and !r7x on r8dio with @r8dio"),
    ["url:https://example.com/a.png", "email:me@x.io", "clock:*lac", "tape:!r7x", "r8dio:r8dio", "handle:@r8dio"]);
  assert.equal(hotlinks("https://example.com/a.png")[0].media, "https://example.com/a.png");
  assert.equal(hotlinks("https://example.com/page")[0].media, undefined);
  assert.deepEqual(brief("I'll go. wow!abc C# (not#tag) https://x.io/#frag @"), ["url:https://x.io/#frag"]);
  assert.deepEqual(brief("'  '"), []);
});

test("a PNG decodes, shrinks to half blocks on the page ground and keeps its colours left and right", () => {
  const image = decodePNG(samplePNG(8, 4));
  assert.deepEqual([image.width, image.height], [8, 4]);
  assert.deepEqual(Array.from(image.rgba.slice(0, 4)), [255, 0, 0, 255]);
  assert.deepEqual(Array.from(image.rgba.slice(7 * 4, 8 * 4)), [0, 0, 255, 255]);
  assert.equal(image.rgba[(3 * 8) * 4 + 3], 0, "the bottom row is see-through");
  const fitted = fitPixels(image, 4, 1, [10, 20, 30]);
  assert.deepEqual([fitted.width, fitted.height], [4, 2]);
  assert.deepEqual(Array.from(fitted.rgb.slice(0, 3)), [255, 0, 0]);
  assert.deepEqual(Array.from(fitted.rgb.slice(3 * 3, 4 * 3)), [0, 0, 255]);
  const rows = halfBlockRows(fitted, [10, 20, 30]);
  assert.equal(rows.length, 1);
  assert.equal((rows[0].match(/▀/g) || []).length, 4);
  assert.match(rows[0], /^\x1b\[38;2;255;0;0m\x1b\[48;2;/);
  // The bottom pixels were see-through, so they take the ground, averaged with the row above.
  assert.match(rows[0], /\x1b\[48;2;\d+;\d+;\d+m▀/);
  const paletted = Buffer.from(samplePNG(2, 2)); paletted[8 + 4 + 4 + 12] = 1; // a bad interlace flag
  assert.throws(() => decodePNG(paletted), /interlaced/);
  assert.throws(() => decodePNG(Buffer.from("not a picture")), /not a PNG/);
  const ppm = decodePPM(Buffer.concat([Buffer.from("P6\n2 1\n255\n"), Buffer.from([1, 2, 3, 4, 5, 6])]));
  assert.deepEqual([ppm.width, ppm.height, ...ppm.rgba], [2, 1, 1, 2, 3, 255, 4, 5, 6, 255]);
});

test("a picture is fetched once, drawn once per size, and a refusal or a stranger's format fails quietly", async () => {
  const asked = [];
  let changes = 0;
  const converted = [];
  const media = new ChatMedia({
    fetch: async (url) => {
      asked.push(url);
      if (url.endsWith("gone.png")) return { ok: false, status: 404, headers: new Map() };
      if (url.endsWith("page")) return { ok: true, headers: new Map([["content-type", "text/html"]]), arrayBuffer: async () => new ArrayBuffer(4) };
      const body = url.endsWith(".gif") ? Buffer.from("GIF89a...") : samplePNG(8, 4);
      return { ok: true, headers: new Map([["content-type", url.endsWith(".gif") ? "image/gif" : "image/png"]]), arrayBuffer: async () => body.buffer.slice(body.byteOffset, body.byteOffset + body.byteLength) };
    },
    onchange: () => { changes += 1; },
    convert: async (bytes, cells, rows) => { converted.push(`${cells}×${rows}`); const image = decodePNG(samplePNG(cells, rows * 2)); return image; },
  });
  const picture = `${AC}/media/paintings/k3d.png`;
  assert.equal(media.rows(picture, 16, 4), null, "nothing yet, the fetch has just started");
  assert.equal(media.rows(picture, 16, 4), null);
  await new Promise((resolve) => setTimeout(resolve, 10));
  assert.equal(asked.filter((url) => url === picture).length, 1, "fetched once");
  assert.equal(changes, 1);
  const rows = media.rows(picture, 16, 4);
  assert.equal(rows.length, 2, "an 8×4 picture at 16 cells by 4 rows stays 8 pixels wide and 4 tall: two rows");
  assert.equal(media.rows(picture, 16, 4), rows, "the same rows again, not redrawn");
  assert.equal(media.rows(picture, 4, 4).length, 1, "a narrower frame shrinks it");
  assert.equal(media.rows("http://insecure/x.png", 16, 4), null);
  assert.equal(media.rows(`${AC}/gone.png`, 16, 4), null);
  assert.equal(media.rows(`${AC}/page`, 16, 4), null);
  assert.equal(media.rows(`${AC}/a.gif`, 16, 4), null);
  await new Promise((resolve) => setTimeout(resolve, 10));
  assert.equal(media.rows(`${AC}/gone.png`, 16, 4), null);
  assert.equal(media.rows(`${AC}/page`, 16, 4), null);
  assert.deepEqual(converted, ["16×4"], "a format Node cannot read goes through the converter at the size asked");
  assert.equal(media.rows(`${AC}/a.gif`, 16, 4).length, 4);
  assert.equal(media.rows(`${AC}/a.gif`, 8, 2), null, "another size converts again…");
  await new Promise((resolve) => setTimeout(resolve, 10));
  assert.deepEqual(converted, ["16×4", "8×2"]);
  assert.equal(media.rows(`${AC}/a.gif`, 8, 2).length, 2, "…and is then drawn");
  assert.equal(changes, 5, "one change per fetch that ended and per picture converted again; the insecure address never started");
  assert.equal(encodePNG(1, 1, new Uint8Array([1, 2, 3, 4])).length > 40, true);
});
