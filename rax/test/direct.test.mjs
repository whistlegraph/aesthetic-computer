import test from 'node:test';
import assert from 'node:assert/strict';
import { canReroute, gameRoutes, gameSocket, ROUTE_PROBE, STRAIGHT } from '../direct.mjs';

test('leave live rounds, training and one-visit sign-ins on their current socket', () => {
  const member = {signedIn:true};
  assert.equal(canReroute({}, 0, member, false), false);
  assert.equal(canReroute({}, 0, member, true), true);
  assert.equal(canReroute({}, -1, member, true), false);
  assert.equal(canReroute({court:{status:'live'}}, 0, member, true), false);
  assert.equal(canReroute({duel:{holders:[0,1]}}, 0, member, true), false);
  assert.equal(canReroute({training:{seat:0}}, 0, member, true), false);
});

class Socket extends EventTarget {
  constructor(url) { super(); this.to = new URL(url); }
  get url() { return this.to.href; }
  close() { this.closed = true; this.dispatchEvent(new Event('close')); }
}
const page = (host) => ({ host });
const url = (host) => new URL(`wss://${host}/play?room=x&protocol=rax-6`);
let at = 0;
const open = (host, to = host) => gameSocket(url(to), { where: page(host), Socket, now: () => at });

test('AC and Rax open play directly and preserve the page URL for sign-in', () => {
  globalThis.raxCountry = 'US';
  for (const host of ['rax.ac', 'p2.rax.ac', 'aesthetic.computer', 'www.aesthetic.computer']) {
    const s = open(host);
    assert.equal(s.to.href, `wss://${STRAIGHT}/rax/play?room=x&protocol=rax-6&country=US`);
    assert.equal(new URL(s.url).host, host);
    s.dispatchEvent(new Event('open')); s.close();
  }
});

test('every other page and every other server keeps the address it was given', () => {
  for (const [host, to] of [['localhost:8888'], ['aesthetic.computer.example.com'], ['rax.ac.example.com'], ['rax.ac', 'nj.rax.ac']])
    assert.equal(open(host, to).to.host, to || host);
  for (const href of ['ws://rax.ac/play', 'wss://rax.ac/rax/agent'])
    assert.equal(gameSocket(new URL(href), {where:page('rax.ac'), Socket}).url, href);
});

test('when the straight road does not open, the edge is next, and the road is tried again later', (t) => {
  t.mock.timers.enable({ apis: ['setTimeout'] });
  const hung = open('rax.ac');
  assert.equal(hung.to.host, STRAIGHT);
  t.mock.timers.tick(4001);
  assert.ok(hung.closed, 'a socket that never answers is let go');
  const fallback = open('rax.ac');
  assert.equal(fallback.to.host, 'rax.ac');
  fallback.dispatchEvent(new Event('open'));
  at += 30001;
  const back = open('rax.ac');
  assert.equal(back.to.host, STRAIGHT);
  back.dispatchEvent(new Event('open'));
  t.mock.timers.tick(60000);
  assert.ok(!back.closed, 'an open one is left alone');
  back.close(); // (a drop in play is not a road that is shut)
  const next = open('rax.ac');
  assert.equal(next.to.host, STRAIGHT);
  next.dispatchEvent(new Event('open'));
});

function fixture(t) {
  t.mock.timers.enable({apis:['setTimeout','Date']});
  const sockets = [], open = gameRoutes(), host = 'aesthetic.computer';
  class Road extends Socket {
    constructor(to, protocol) {
      super(to);
      this.protocol = protocol;
      this.sent = [];
      sockets.push(this);
    }
    send(data) { this.sent.push(data); }
    start() { this.readyState = 1; this.dispatchEvent(new Event('open')); this.onopen?.(); }
    reply(ms) { t.mock.timers.tick(ms); this.onmessage({data:'!'}); }
  }
  const join = () => {
    const s = open(new URL('wss://aesthetic.computer/rax/play?room=origin&account=1&passage=test'),
      {where:page(host), Socket:Road, now:Date.now});
    s.start();
    return s.raxRoute;
  };
  const trouble = (route, ms = 2100) => {
    for (let i = 0; i < ms; i += 100) {
      assert.equal(route.switchIfSlow(2800), false);
      t.mock.timers.tick(100);
    }
    return sockets.at(-1);
  };
  return {join,trouble,sockets};
}

test('switch both ways only after sustained delay and two good replies, without probe credentials', t => {
  const {join,trouble,sockets} = fixture(t);
  const first = join();
  trouble(first, 1900);
  first.switchIfSlow(80);
  assert.equal(sockets.length, 1);
  const probe = trouble(first);
  assert.equal(probe.to.href, 'wss://aesthetic.computer/rax/play');
  assert.equal(probe.protocol, ROUTE_PROBE);
  probe.start();
  probe.reply(90);
  assert.equal(first.switchIfSlow(2700), false);
  probe.reply(100);
  assert.deepEqual(probe.sent,['?','?']);
  assert.equal(first.switchIfSlow(2700), true);
  assert.ok(probe.closed);
  const next = join();
  assert.equal(next.name,'edge');
  trouble(next, 29000);
  assert.equal(sockets.length,3,'cooldown');
  const reverse = trouble(next);
  assert.equal(reverse.to.href, 'wss://ca.rax.ac/rax/play');
  reverse.start();
  reverse.reply(70);
  reverse.reply(80);
  assert.equal(next.switchIfSlow(2500), true);
  assert.equal(join().name,'direct');
});

test('a slow, late or abandoned probe cannot move a live game', t => {
  const {join,trouble} = fixture(t);
  const route = join();
  const slow = trouble(route);
  slow.start();
  slow.reply(210);
  route.switchIfSlow(1500);
  t.mock.timers.tick(250);
  route.switchIfSlow(1500);
  slow.reply(250);
  assert.equal(route.switchIfSlow(1500), false);
  t.mock.timers.tick(10000);
  const recovered = trouble(route);
  recovered.start();
  recovered.reply(40); recovered.reply(40);
  assert.equal(route.switchIfSlow(120), false);
  t.mock.timers.tick(10000);
  const stale = trouble(route);
  stale.start();
  t.mock.timers.tick(2501);
  stale.reply(10);
  assert.ok(stale.closed);
  assert.equal(route.switchIfSlow(1500), false);
  t.mock.timers.tick(10000);
  const hidden = trouble(route);
  hidden.start();
  route.reset();
  hidden.reply(10);
  assert.ok(hidden.closed);
  assert.equal(route.switchIfSlow(1500), false);
  assert.equal(join().name,'direct');
});

test('a game socket which opened and then timed out retries the other route', t => {
  const {join} = fixture(t);
  join().timeout();
  const edge = join();
  assert.equal(edge.name,'edge');
  edge.timeout();
  assert.equal(join().name,'direct');
});
