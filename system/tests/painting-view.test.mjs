import test from "node:test";
import assert from "node:assert/strict";
import { changePaintingVisibility } from "../backend/painting-visibility.mjs";
import { recordingFrames, recordingHistory } from "../public/aesthetic.computer/lib/painting-playback.mjs";
import * as viewer from "../public/aesthetic.computer/disks/painting.mjs";
import {
  cancelPaintingCommand, isPaintingCommand, paintingCommand, prefillPaintingCommand,
} from "../public/aesthetic.computer/disks/common/painting-command.mjs";

const image = (name, width = 30, height = 20) => ({ name, width, height });
const record = [
  { label: "new", painting: image("paper") },
  { label: "line:4~red", painting: image("red") },
  { label: "no" }, { label: "yes" }, { label: "no" },
  { label: "line~blue", painting: image("blue") },
  { label: "yes" }, { label: "right", painting: image("turned", 20, 30) },
];
const saved = image("final", 20, 30);

test("Replay can seek across undo, redo and branches without altering the editor", () => {
  const before = structuredClone(record);
  const frames = recordingFrames(record, saved);
  assert.deepEqual(frames.map(f => f.painting.name),
    ["paper","red","paper","red","paper","blue","blue","final"]);
  assert.deepEqual(record, before);
  assert.equal(frames[1].label, "line:4 red");
  assert.equal(frames[3].painting, record[1].painting);
});

test("A reloaded canvas keeps its undo limit, redo position and branch", () => {
  const snapshots = Array.from({ length: 40 }, (_, n) => ({ painting: image(n) }));
  const redo = recordingHistory([...snapshots, { label: "no" }], 32);
  assert.equal(redo.history.length, 32);
  assert.equal(redo.history[0].name, 8);
  assert.equal(redo.history[redo.cursor].name, 38);
  assert.equal(redo.history[redo.cursor + 1].name, 39);
  const branched = recordingHistory(record, 32);
  assert.deepEqual(branched.history.map(p => p.name), ["paper", "blue", "turned"]);
  assert.equal(branched.cursor, 2);
});

function setup(width, hidden = false) {
  const visible = new Map();
  class Button {
    constructor(txt, pos, font, pad) {
      this.txt = txt;
      this.pad = pad;
    }
    get width() { return this.pad ? this.txt.length * 6 + 2 * this.pad : this.txt.length * 4 + 4; }
    get height() { return this.pad ? 12 + 2 * this.pad : 11; }
    reposition({ x, y }, label) {
      if (label) this.txt = label;
      this.x = x;
      this.y = y;
    }
    paint() { visible.set(this.txt, this); }
    act(e, handler) { if (!this.disabled && e.click === this.txt) return handler(); }
  }
  const out = { visible, recordingLoads: 0 };
  const original = [{ label: "a separate drawing", painting: image("unrelated") }];
  const api = {
    system: { nopaint: { record: original } },
    params: ["aB3"], colon: [], query: {},
    screen: { width, height: 200 },
    ui: { TextButton: Button, TextButtonSmall: Button },
    send() {}, hud: { label() {} },
    store: { "painting-code:aB3": { code: "aB3", slug: "2026.12.17.11.37.20.294", handle: "test", nuked: hidden } },
    gizmo: { EllipsisTicker: class {} },
    net: { waitForPreload() {}, preloaded() {}, web(url) { out.url = url; } },
    get: { painting(id, options) {
      return { async by(handle) {
        assert.equal(handle, "test");
        if (!options?.record) {
          assert.equal(id, "aB3");
          return { img: saved };
        }
        assert.equal(id, "2026.12.17.11.37.20.294");
        out.recordingLoads++;
        return record;
      } };
    } },
    wipe() {}, ink: () => api, box: () => api, write(text) { out.caption = text; }, needsPaint() {},
    paste(p, x, y, scale) { out.image = p; out.scale = scale; out.bottom = y + scale * p.height; },
    download(filename, painting, opts) { out.download = { filename, painting, opts }; },
    print(slug) { out.print = slug; },
  };
  function paint() {
    visible.clear();
    viewer.paint(api);
    assert.equal(api.system.nopaint.record, original);
    for (const [name, b] of visible) {
      assert.ok(b.x >= 0 && b.x + b.width <= width && b.y >= out.bottom, name + " fits outside the image");
      for (const [other, c] of visible) {
        if (b !== c && b.y === c.y) assert.ok(b.x + b.width <= c.x || c.x + c.width <= b.x, name + " overlaps " + other);
      }
    }
  }
  async function act(name, click, shift) {
    viewer.act({ ...api, event: { is: e => e === name, click, shift } });
    await new Promise(resolve => setImmediate(resolve));
    paint();
  }
  return { api, out, paint, act };
}

test("Viewer starts on the PNG, loads the ZIP on demand and keeps export targets stable", async () => {
  for (const width of [160,200,320,360,702]) {
    const { api, out, paint, act } = setup(width);
    viewer.boot(api);
    await new Promise(resolve => setImmediate(resolve));
    paint();
    assert.equal(out.recordingLoads, 0);
    assert.equal(out.image, saved);
    assert.deepEqual([...out.visible.keys()], ["<", "Play", ">", "Download", "Comment", "Print"]);
    await act("keyboard:down:arrowleft");
    assert.equal(out.image.name, "blue");
    await act("keyboard:down:arrowleft", null, true);
    assert.equal(out.image.name, "paper");
    await act("keyboard:down:arrowright");
    assert.equal(out.image.name, "red");
    await act(null, "Download");
    assert.equal(out.download.filename, "painting-aB3.png");
    assert.equal(out.download.painting, saved);
    assert.equal(out.download.opts.scale, 1);
    await act(null, "Print");
    assert.equal(out.print, "aB3.png");
    await act(null, "Comment");
    assert.match(out.url, /mime\/#\/media\/painting\/aB3\?comment=1$/);
    await act("keyboard:down:arrowright", null, true);
    assert.equal(out.image, saved);
    assert.equal(out.visible.get(">").disabled, true);
    await act("keyboard:down:space");
    assert.equal(out.image.name, "paper");
    assert.ok(out.visible.has("Pause"));
    assert.equal(out.recordingLoads, 1);
    viewer.leave();
  }
});

test("Portrait mode keeps attribution and touch controls clear of each other", async () => {
  for (const width of [160, 179, 180, 195, 220]) {
    const { api, out, paint, act } = setup(width);
    api.screen.height = 365;
    viewer.boot(api);
    await new Promise(resolve => setImmediate(resolve));
    paint();
    assert.equal(out.caption, "@test");
    const prev = out.visible.get("<");
    const download = out.visible.get("Download");
    assert.ok(prev.width >= 18 && prev.height >= 22);
    assert.ok(prev.y + prev.height < download.y && download.x >= 18);
    const nextX = out.visible.get(">").x;
    await act("keyboard:down:space");
    assert.equal(out.visible.get(">").x, nextX, "Play and Pause share a fixed slot");
    viewer.leave();
  }
});

test("A short desktop window preserves 1:1 pixels and supports keyboard zoom and download", async () => {
  const { api, out, paint, act } = setup(702);
  api.screen.height = 195;
  api.get.painting = () => ({ async by() { return { img: image("moon", 200, 160) }; } });
  viewer.boot(api);
  await new Promise(resolve => setImmediate(resolve));
  paint();
  assert.equal(out.scale, 1);
  const key = (name, more = {}) => {
    viewer.act({ ...api, event: { is: e => e === name, ...more } });
    viewer.paint(api);
  };
  key("keyboard:down:z", { meta: true });
  assert.equal(out.scale, 1);
  key("keyboard:down:z");
  assert.equal(out.scale, 2);
  key("keyboard:up:z");
  assert.equal(out.scale, 1);
  key("keyboard:down:d", { ctrl: true });
  assert.equal(out.download, undefined);
  await act("keyboard:down:d");
  assert.equal(out.download.painting.name, "moon");
  viewer.leave();
});

test("Viewing a dropped recording leaves the active drawing and recording intact", () => {
  const { api, out, paint } = setup(320);
  api.params = [];
  const active = api.system.painting = image("active");
  api.system.nopaint.droppedRecord = record;
  viewer.boot(api);
  paint();
  assert.equal(out.image.name, "turned");
  assert.equal(api.system.painting, active);
  assert.equal(api.system.nopaint.droppedRecord, undefined);
  assert.deepEqual([...out.visible.keys()], ["<", "Play", ">", "Download"]);
  viewer.leave();
});

test("Unlisted paintings have no discussion, owner menu or destructive button", async () => {
  const { api, out, paint } = setup(380, true);
  viewer.boot(api);
  await new Promise(resolve => setImmediate(resolve));
  paint();
  assert.deepEqual([...out.visible.keys()], ["<", "Play", ">", "Download", "Print"]);
  viewer.leave();
});

test("Visibility is owner-scoped, case-sensitive, excludes WIPs, and never deletes a mirror on hide", async () => {
  let writes = 0, deletes = 0, hidden;
  const update = (body, user = { sub: "tester" }) => changePaintingVisibility({
    async findOneAndUpdate(query, change) {
      writes++;
      assert.deepEqual(query.status, { $ne: "wip" });
      if (query.code !== "aB3" || query.user !== "tester") return null;
      hidden = change.$set.nuked;
      return { atproto: { rkey: "test-only" } };
    },
  }, user, { ext: "png", code: "aB3", action: "hide", ...body }, async key => {
    deletes++;
    assert.equal(key, "test-only");
    return { error: "offline" };
  });
  assert.equal((await update({}, null)).status, 401);
  for (const invalid of [{ext:"zip"}, {code:{$ne:""}}, {action:"delete"}, {action:"nuke"}, {code:"aB3 #Abc"}]) {
    assert.equal((await update(invalid)).status, 400);
  }
  assert.equal(writes, 0);
  assert.equal((await update({}, {sub:"other"})).status, 404);
  assert.equal((await update({code:"ab3"})).status, 404);
  assert.equal((await update({})).status, 200);
  assert.equal(hidden, true);
  await update({action:"unhide"});
  assert.equal(hidden, false);
  assert.equal(deletes, 0);
  const response = await update({action:"nuke",confirmed:true});
  assert.equal(deletes, 1);
  assert.equal(response.mirror, "failed");
  assert.equal(response.hidden, true);
});

test("A link only prefills the command. A nuke needs a second matching, manually submitted line", async () => {
  const writes = [], notices = [], store = { "painting-code:aB3": { nuked: false } };
  const api = { user: { sub: "owner" }, store, notice: m => notices.push(m), net: {
    async userRequest(method, url, body) {
      assert.equal(method, "PUT");
      assert.equal(url, "/api/track-media");
      writes.push(body);
      return { status: 200, code: body.code, hidden: body.action !== "unhide" };
    },
  } };
  for (const verb of ["hide", "unhide", "nuke"]) {
    assert.ok(isPaintingCommand(verb + " #aB3"));
    assert.ok(isPaintingCommand(" " + verb.toUpperCase() + "~#aB3"));
    prefillPaintingCommand({ params: ["#aB3","confirm","!autorun"], jump: route =>
      assert.equal(route, "prompt~" + verb + " #aB3") }, verb);
  }
  assert.equal(isPaintingCommand("hidden"), false);
  await paintingCommand({ ...api, user:null }, "hide #aB3");
  for (const text of ["hide", "hide aB3", "unhide #aB3 #abc", "nuke #aB3 confirm", "nuke #z99 confirm"]) {
    await paintingCommand(api, text);
  }
  assert.equal(writes.length, 0);
  await paintingCommand(api,"hide #aB3");
  assert.equal(store["painting-code:aB3"].nuked, true);
  await paintingCommand(api,"unhide #aB3");
  assert.equal(store["painting-code:aB3"].nuked, false);
  await paintingCommand(api,"nuke #aB3");
  assert.match(notices.at(-1),/ATProto/);
  cancelPaintingCommand();
  await paintingCommand(api,"nuke #aB3 confirm");
  assert.equal(writes.length, 2);
  await paintingCommand(api,"nuke #aB3 confirm");
  assert.equal(writes.length, 2, "repeating a stale confirmation cannot arm it");
  await paintingCommand(api,"nuke #aB3");
  await paintingCommand({ ...api, user: { sub: "other" } }, "nuke #aB3 confirm");
  assert.equal(writes.length, 2, "an account switch cancels the confirmation");
  await paintingCommand(api,"nuke #aB3");
  await paintingCommand(api,"nuke #aB3 confirm");
  assert.deepEqual(writes.at(-1), { ext:"png", code:"aB3", action:"nuke", confirmed:true });
  await paintingCommand(api,"nuke #aB3 confirm");
  assert.equal(writes.length, 3, "each confirmation is single-use");
});
