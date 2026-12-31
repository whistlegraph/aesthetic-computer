import test from "node:test";
import assert from "node:assert/strict";
import { Mesh, meshSnapshot } from "../src/mesh.mjs";
import { cleanText, headerAction, renderFrame, textWidth } from "../src/render.mjs";

const machine = (name, n, online = true) => ({
  ID: String(n), HostName: name, DNSName: name + ".lab.example.", OS: "linux",
  TailscaleIPs: ["100.80.0." + n], Online: online, LastHandshake: "0001-01-01T00:00:00Z",
});
function profile() {
  return {
    BackendState: "Running", CurrentTailnet: { Name: "mesh.example.net" },
    Self: machine("laptop", 1),
    Peer: { c: machine("asleep", 4, false), b: machine("studio", 3), a: machine("desk", 2) },
  };
}

function panel(t, ping) {
  const data = profile(), calls = [];
  const mesh = new Mesh({
    redraw() {}, close: () => mesh.dispose(),
    call: async (args, signal) => {
      calls.push(args);
      return args[0] === "status" ? JSON.stringify(data) : ping(args, signal);
    },
  });
  t.after(() => mesh.dispose());
  return { data, mesh, calls };
}

test("Mesh uses the active profile and drops control characters, credentials and public endpoints", () => {
  const data = profile();
  data.AuthURL = "private login";
  data.User = { member: { LoginName: "private owner" } };
  Object.assign(data.Peer.b, { PublicKey: "private key", CurAddr: "private endpoint",
    DNSName: "studio\n\x1b\u202e.lab.example.", TailscaleIPs: ["--bad", "fd00::3", "100.80.0.3"] });
  const result = meshSnapshot(data);
  assert.equal(result.network, "mesh.example.net");
  assert.deepEqual(result.peers.map(p => p.name), ["desk", "studio", "asleep"]);
  assert.equal(result.peers[1].ip, "100.80.0.3");
  assert.doesNotMatch(JSON.stringify(result), /private|--bad|\\n|\\u001b|\u202e/);
  for (const BackendState of ["NeedsLogin", "NeedsMachineAuth", "Stopped", "Starting", "unknown"]) {
    const stopped = meshSnapshot({ ...data, BackendState });
    assert.ok(stopped.message);
    assert.deepEqual(stopped.peers, []);
    assert.ok(!stopped.self);
  }
});

test("checking one peer distinguishes discovery from a working tunnel", async t => {
  const { mesh, calls } = panel(t, async args => {
    if (args.at(-1) === "100.80.0.3") return "pong from studio (100.80.0.3) in 13ms";
    if (args.includes("--tsmp")) throw Object.assign(new Error(), { stderr: "no reply" });
    return "pong from desk (100.80.0.2) via private endpoint in 25ms";
  });
  assert.deepEqual(calls, []);
  await mesh.refresh();
  assert.deepEqual(calls, [["status", "--json"]]);
  await mesh.key("\r");
  assert.equal(mesh.results.get(mesh.current.id).result, "Discovery only");
  assert.deepEqual(calls.filter(a => a[0] === "ping"), [
    ["ping", "--tsmp", "--c=1", "--timeout=2s", "100.80.0.2"],
    ["ping", "--c=1", "--timeout=2s", "100.80.0.2"],
  ]);
  mesh.key("\x1b[B");
  await mesh.check();
  assert.equal(mesh.results.get(mesh.current.id).result, "13ms");
  mesh.key("G");
  await mesh.check();
  assert.equal(calls.filter(a => a[0] === "ping").length, 3, "offline peers are not probed");
});

test("a profile change cancels checks even if a different network reuses the same IP", async t => {
  const { data, mesh, calls } = panel(t);
  await mesh.refresh();
  data.CurrentTailnet.Name = "other.example.net";
  await mesh.check();
  assert.equal(mesh.snapshot.network, "other.example.net");
  assert.equal(calls.length, 2);
  assert.ok(calls.every(args => args[0] === "status"));
  assert.equal(mesh.results.size, 0);
});

test("refresh keeps the selected peer, expires old results and measures only current traffic", async t => {
  const { mesh, data } = panel(t, async () => "pong from desk in 30ms");
  await mesh.refresh();
  const selected = mesh.current;
  await mesh.check();
  mesh.results.get(selected.id).time -= 61000;
  data.Peer.d = { ...machine("aardvark", 5), RxBytes: 100000 };
  data.Peer.a.TxBytes = 500;
  mesh.snapshot.time = Date.now() - 5000;
  await mesh.key("r");
  assert.equal(mesh.current.name, "desk");
  assert.equal(mesh.results.size, 0);
  assert.ok(mesh.rates[0] > 0 && mesh.rates[0] <= 100);
  assert.match(renderFrame({ mesh }, 90, 15, false), /█  ↕ \d+ B\/s/);
  data.BackendState = "Stopped";
  await mesh.refresh();
  assert.deepEqual(mesh.rates, []);
  assert.doesNotMatch(renderFrame({ mesh }, 80, 14, false), /desk|studio|100\.80/);
});

test("a delayed check cannot update a closed tab or launch a second ping", async t => {
  const wait = Promise.withResolvers(), active = Promise.withResolvers();
  const { mesh, calls } = panel(t, async (_, signal) => {
    active.resolve(signal);
    return wait.promise;
  });
  await mesh.refresh();
  const pending = mesh.check();
  const signal = await active.promise;
  await mesh.check();
  mesh.key("\x1b");
  assert.equal(signal.aborted, true);
  wait.resolve("pong from desk in 50ms");
  await pending;
  assert.equal(mesh.results.size, 0);
  assert.deepEqual(mesh.peers, []);
  assert.equal(calls.filter(a => a[0] === "ping").length, 1);
});

test("missing and failed local CLI calls show no raw output and can retry", async t => {
  const { mesh } = panel(t);
  const original = mesh.call;
  mesh.call = async () => { throw Object.assign(Error("private paths"), { code: "ENOENT" }); };
  await mesh.refresh();
  assert.match(mesh.snapshot.message, /not found/);
  mesh.call = async () => "bad data with private paths";
  await mesh.refresh();
  assert.match(mesh.snapshot.message, /Cannot read/);
  assert.doesNotMatch(renderFrame({ mesh }, 32, 10, true), /private paths/);
  mesh.call = original;
  await mesh.refresh();
  assert.equal(mesh.peers.length, 3);
});

test("peer selection, pointer controls and fixed cell counts survive resize", async t => {
  const { mesh, data } = panel(t, async () => "pong from desk in 6ms");
  for (let i = 5; i <= 30; i++) data.Peer[i] = machine("node-" + i, i);
  data.Peer.c.DNSName = "長い名前".repeat(16) + ".lab.example.";
  const state = { mesh, input: "kept draft", entries: [{ kind: "user", text: "kept prompt" }] };
  await mesh.refresh();
  for (const width of [32, 44, 53, 60, 73, 74, 80, 120]) {
    for (const height of [10, 16, 30]) {
      const screen = cleanText(renderFrame(state, width, height, true));
      assert.doesNotMatch(screen, /kept|undefined/);
      assert.match(screen, /∿ Mesh  mesh.example.net/);
      const rows = screen.split("\n");
      assert.equal(rows.length, height);
      assert.ok(rows.every(row => textWidth(row) === width));
      const selected = mesh.hits.filter(h => h.peer);
      mesh.pointer({ click: true, x: 6, y: selected[1].row });
      assert.equal(mesh.current.id, selected[1].peer);
      mesh.pointer({ wheel: -1 });
      assert.equal(mesh.current.id, selected[0].peer);
      mesh.key("\x1b[6~");
      assert.equal(mesh.index, mesh.pageSize);
      mesh.key("g");
    }
  }
  const check = mesh.hits.find(h => h.key === "\r");
  await mesh.pointer({ release: true, x: check.left, y: check.row });
  assert.match(renderFrame(state, 32, 10, false), /6ms/);
  mesh.key("G");
  assert.match(renderFrame(state, 32, 10, false), /Offline/);
  const back = mesh.hits.find(h => h.key === "\x1b");
  mesh.pointer({ click: true, x: back.right, y: back.row });
  assert.equal(mesh.closed, true);
  assert.equal(state.input, "kept draft");
});

test("the wave and the adjacent controls have distinct targets in both layouts", () => {
  for (const name of ["pro", "piece"]) for (const width of [32, 56, 84, 120]) {
    const state = { profile: { name }, canMesh: true, chat: { open: false },
      entries: [], input: "", account: "@me", eggName: "finch" };
    const lines = renderFrame(state, width, 16, false).split("\n");
    const y = lines.findIndex(line => line.includes("∿")) + 1;
    assert.ok(y);
    const row = lines[y - 1];
    if (width >= 56) assert.match(row, /∿ Mesh/);
    for (const [icon, action] of [["📬", "amail"], ["∿", "mesh"], ["💬", "messages"]]) {
      const x = 1 + textWidth(row.split(icon)[0]);
      assert.equal(headerAction(state, width, 16, x, y), action);
    }
    assert.doesNotMatch(renderFrame({ ...state, canMesh: false }, width, 16, false), /∿/);
  }
});
