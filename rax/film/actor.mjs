// 🎭 An actor: a scripted player. It joins rax the way a browser does (the
// same socket, the same commands at the same rate) and is told what to do in
// sentences: walk there, face that, say this, ride to a floor.
import WebSocket from 'ws';
import { HZ, PROTOCOL } from '../world.mjs';
import { aim, turn } from './camera.mjs';
import { inCar } from '../elevator.mjs';

import { clock } from './clock.mjs';
const sleep = (ms) => clock.sleep(ms);

export class Actor {
  // `base` is the server (http://127.0.0.1:8798); `token` is what the server's
  // verifyIdentity is given, so a film's own server can cast any handle.
  constructor({ base, handle, token = handle }) {
    Object.assign(this, { base, handle, token, room: null, seat: -1, me: null, tower: null, said: [] });
    this.owner = null; // kept across rooms: a ride's passage is bound to it
    this.seq = 0;
    this.sent = [];
    this.control = { fwd: 0, right: 0, yaw: 0, pitch: 0, jump: false, up: false, down: false, bike: false };
    this.waiting = new Set();
  }
  // Resolve when a message passes `test` (or reject after `ms`).
  until(test, ms = 8000, what = 'a reply') {
    return new Promise((resolve, reject) => {
      const entry = { test, resolve };
      this.waiting.add(entry);
      setTimeout(() => {
        if (this.waiting.delete(entry)) reject(Error(`@${this.handle} waited ${ms} ms for ${what}`));
      }, ms).unref?.();
    });
  }
  async enter(room = 'lobby', passage = null) {
    this.leave();
    const url = new URL('./play', this.base.endsWith('/') ? this.base : this.base + '/');
    url.protocol = url.protocol === 'https:' ? 'wss:' : 'ws:';
    url.search = new URLSearchParams({ room, protocol: PROTOCOL, account: '1', ...(passage ? { passage } : {}) });
    const ws = (this.ws = new WebSocket(url));
    Object.assign(this, { room, seat: -1, me: null, seq: 0, sent: [], tower: null, pinged: 0 });
    ws.on('close', (code, reason) => { if (ws === this.ws) console.error(`actor @${this.handle}: socket closed ${code}${reason?.length ? ' ' + reason : ''}`); });
    ws.on('message', (raw) => {
      if (ws !== this.ws) return;
      const d = JSON.parse(raw);
      if (d.type === 'welcome' || d.type === 'role') this.seat = d.seat;
      if (d.type === 'identity') this.owner = d.token;
      if (d.type === 'tower') this.tower = d;
      if (d.type === 'arrival') { this.control.yaw = d.yaw; this.control.pitch = d.pitch || 0; }
      if (d.type === 'debug-rate' && d.rate > 0) this.rate = d.rate; // (the room's clock, slowed for a film's slow motion)
      if (d.type === 'welcome' && d.simulationRate > 0) this.rate = d.simulationRate;
      if (d.type === 'said') this.said.push(d);
      if (d.type === 'snapshot') {
        const p = this.seat >= 0 ? d.players[this.seat] : null;
        if (d.bikes) this.bikes = d.bikes; // 🛵 the room's bikes: [id, x, y, z, yaw, rider, …]
        if (p) {
          // A fresh body starts its own count of commands.
          if (!this.me) this.seq = d.acks[this.seat] || 0;
          this.me = p;
        }
        return;
      }
      for (const w of [...this.waiting]) if (w.test(d)) { this.waiting.delete(w); w.resolve(d); }
    });
    await new Promise((resolve, reject) => { ws.once('open', resolve); ws.once('error', reject); });
    const seated = this.until((d) => (d.type === 'role' || d.type === 'presence') && this.seat >= 0, 8000, 'a seat');
    ws.send(JSON.stringify({ type: 'identity', token: this.owner || undefined }));
    ws.send(JSON.stringify({ type: 'account', accessToken: this.token }));
    await seated;
    for (let i = 0; i < 200 && !this.me; i++) await sleep(10);
    if (!this.me) throw Error(`@${this.handle} was seated but never appeared`);
    this.control.yaw = this.me.yaw || 0;
    clearInterval(this.timer);
    // One command for each tick the room steps: as many a second as its clock runs (a slowed room takes fewer).
    const dt = 1000 / HZ;
    let last = performance.now(), owed = 0;
    this.rate ||= 1;
    if (!clock.virtual) this.timer = setInterval(() => {
      const now = performance.now();
      owed += (now - last) * this.rate;
      last = now;
      const due = Math.floor(owed / dt);
      if (!due) return;
      owed -= due * dt;
      this.tick(Math.min(12, due));
    }, dt / 2);
    return this;
  }
  leave() {
    clearInterval(this.timer);
    const ws = this.ws;
    this.ws = null;
    if (ws && ws.readyState <= WebSocket.OPEN) ws.close();
  }
  send(data) {
    if (this.ws?.readyState === WebSocket.OPEN) this.ws.send(JSON.stringify(data));
  }
  // One command a tick, the last twelve sent again so a lost message costs nothing.
  tick(count = 1) {
    if (!this.me || this.ws?.readyState !== WebSocket.OPEN) return;
    const c = this.control;
    for (let i = 0; i < count; i++) {
      this.sent.push({ seq: ++this.seq, fwd: c.fwd, right: c.right, yaw: c.yaw, pitch: c.pitch, buttons: (c.jump || c.up ? 1 : 0) | (c.crouch ? 2 : 0), rag: !!c.rag, duck: c.down, bike: c.bike, use: !!c.use, fire: !!c.rocket, ...(c.flip ? { flip: true } : {}) });
      c.jump = false; c.bike = false; c.use = false; c.rocket = false; c.flip = false;
    }
    this.sent = this.sent.slice(-12);
    this.send({ type: 'input', commands: this.sent });
    // 🔒 Offline (clock.mjs virtual), the room steps only once this is in: a ping after it, answered in order, says so.
    if (clock.virtual) { const at = ++this.pinged; this.send({ type: 'ping', at }); return this.until((d) => d.type === 'pong' && d.at === at, 5000, 'the room to hear the move'); }
  }
  get at() { return this.me ? { x: this.me.x, y: this.me.y, z: this.me.z } : null; }
  wait(seconds) { return sleep(seconds * 1000); }
  // Turn to a bearing (degrees) or toward a point [x, z], over `seconds`.
  async face(where, seconds = 0.5) {
    const to = Array.isArray(where) ? aim(this.me, { x: where[0], y: this.me.y, z: where[1] }).yaw : where;
    const from = this.control.yaw, sweep = turn(from, to), steps = Math.max(1, Math.round(seconds * 30));
    for (let i = 1; i <= steps; i++) {
      const k = i / steps, e = k < 0.5 ? 2 * k * k : 1 - (-2 * k + 2) ** 2 / 2;
      this.control.yaw = (from + sweep * e + 360) % 360;
      await sleep((seconds * 1000) / steps);
    }
  }
  // Walk to a spot. `pace` is how hard the stick is pushed: 0.35 strolls, 1 runs.
  async walkTo(x, z, { pace = 0.4, within = 0.2, turnFirst = 0.35, patience = 12 } = {}) {
    if (turnFirst) await this.face([x, z], turnFirst);
    const end = clock.now() + patience * 1000;
    for (;;) {
      const dx = x - this.me.x, dz = z - this.me.z, far = Math.hypot(dx, dz);
      if (far <= within) break;
      if (clock.now() > end) { this.control.fwd = 0; throw Error(`@${this.handle} could not reach ${x}, ${z} (at ${this.me.x.toFixed(2)}, ${this.me.z.toFixed(2)})`); }
      this.control.yaw = aim(this.me, { x, y: this.me.y, z }).yaw;
      this.control.fwd = Math.min(pace, Math.max(0.18, far * 0.5)); // ease into the mark
      await sleep(1000 / 30);
    }
    this.control.fwd = 0;
    await sleep(120); // come to rest
  }
  jump() { this.control.jump = true; }
  // 🛹 On a skateboard in the air, a kickflip (C on the keys: skateboard.mjs).
  flip() { this.control.flip = true; }
  // 🤸 Crouch held (C): in the air with a direction held, a flip (footwork.mjs), forward a front flip, back a backflip.
  tuck(on = true) { this.control.crouch = on; }
  // 🔫 Use what is in hand once (a gun fires, a thing is thrown), as a click does.
  fire() { this.control.use = true; }
  // 🚀 A rocket, as the fire button sends one (match.mjs shoot).
  rocket() { this.control.rocket = true; }
  // Point the eyes at [x, y, z] (y in metres: a chest stands at about 1.1), over `seconds`.
  async aimAt([x, y, z], seconds = 0.4) {
    await this.face([x, z], seconds);
    const d = Math.hypot(x - this.me.x, z - this.me.z);
    this.control.pitch = (Math.atan2(y - (this.me.y - 0.55), d) * 180) / Math.PI; // (from the hand, a little under the eye)
  }
  // 🛵 On or off the cabin bike (bike.mjs), as B does. Resolves when the world says so.
  // 🛵 Bikes stand parked (bike.mjs BOARD): walk up to the room's nth bike, in the order of their ids, and get in.
  async board(n = 0, { pace = 0.45 } = {}) {
    const bike = [...(this.bikes || [])].sort((p, q) => String(p[0]).localeCompare(String(q[0]), 'en', { numeric: true }))[n];
    if (!bike) throw Error(`@${this.handle} found no bike ${n} here`);
    await this.walkTo(bike[1], bike[3], { pace, within: 0.5 }); // (close: the nearest free bike is the one got in to)
    await this.mount();
  }
  async mount(on = true) {
    if (!!this.me?.bike === on) return;
    this.control.bike = true; // (once: B is a toggle, so pressing again could undo it)
    const end = clock.now() + 3000;
    while (!!this.me?.bike !== on && clock.now() < end) await sleep(20);
    if (!!this.me?.bike !== on) throw Error(`@${this.handle} could not get ${on ? "on" : "off"} the bike (at ${this.me?.x?.toFixed(2)}, ${this.me?.y?.toFixed(2)}, ${this.me?.z?.toFixed(2)}; bikes ${JSON.stringify((this.bikes || []).map((b) => b.slice(0, 6)))})`);
  }
  // Hold the bike's lift (space) or let it sink (shift) for `seconds`.
  async lift(seconds, way = 1) {
    this.control.up = way > 0; this.control.down = way < 0;
    await sleep(seconds * 1000);
    this.control.up = this.control.down = false;
  }
  // 🛵 Fly the bike to a point in the air [x, y, z] (y at the eyes): it looks
  // there and goes, easing in as it arrives. `pace` is the throttle.
  async flyTo(x, y, z, { pace = 0.8, within = 0.8, patience = 20 } = {}) {
    const end = clock.now() + patience * 1000;
    for (;;) {
      const dx = x - this.me.x, dy = y - this.me.y, dz = z - this.me.z, far = Math.hypot(dx, dy, dz);
      if (far <= within) break;
      if (clock.now() > end) { this.control.fwd = 0; throw Error(`@${this.handle} could not fly to ${x}, ${y}, ${z}`); }
      const to = aim(this.me, { x, y, z });
      this.control.yaw = to.yaw;
      this.control.pitch = Math.max(-70, Math.min(70, to.pitch ?? Math.atan2(dy, Math.hypot(dx, dz)) * 180 / Math.PI));
      this.control.fwd = Math.min(pace, Math.max(0.15, far * 0.25));
      await sleep(1000 / 30);
    }
    this.control.fwd = 0;
  }
  say(text) { this.send({ type: 'say', text }); }
  // 🙋 An emote (../emotes.mjs: wave, cheer, point, clap), held `seconds` or its own length.
  emote(name, seconds) { this.send({ type: 'emote', name, ...(seconds ? { seconds } : {}) }); }
  // 🏢 Make a floor number this handle's own.
  async take(number) {
    const reply = this.until((d) => d.type === 'elevator-result', 6000, 'the elevator');
    this.send({ type: 'take-floor', number });
    const r = await reply;
    if (r.error) throw Error(`@${this.handle} could not take ${number}: ${r.error}`);
    return r;
  }
  // 🛗 From inside the car: to a number, a handle, 'home', 'g', 'up' or 'down'.
  // Resolves standing in the car on the floor arrived at.
  async ride(to) {
    const reply = this.until((d) => d.type === 'travel' || d.type === 'elevator-result', 6000, 'the elevator');
    this.send({ type: 'elevator', to: String(to) });
    const r = await reply;
    if (r.type !== 'travel') throw Error(`@${this.handle} could not ride to ${to}: ${r.error}`);
    const arrived = this.until((d) => d.type === 'arrival', 8000, 'the doors');
    await this.enter(r.room, r.passage);
    await arrived;
    for (let i = 0; i < 100 && !inCar(this.me); i++) await sleep(10);
    return r.ride;
  }
}
