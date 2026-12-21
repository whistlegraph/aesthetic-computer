import test from 'node:test';
import assert from 'node:assert/strict';
import { gameSocket, STRAIGHT } from '../direct.mjs';

class Socket extends EventTarget {
  constructor(url) { super(); this.to = new URL(url); }
  get url() { return this.to.href; }
  close() { this.closed = true; this.dispatchEvent(new Event('close')); }
}
const page = (host) => ({ host });
const url = (host) => new URL(`wss://${host}/play?room=x&protocol=rax-6`);
let at = 0;
const open = (host, to = host) => gameSocket(url(to), { where: page(host), Socket, now: () => at });

test('a page on rax.ac opens its game straight, and still calls it its own server', () => {
  globalThis.raxCountry = 'US';
  for (const host of ['rax.ac', 'p2.rax.ac']) {
    const s = open(host);
    assert.equal(s.to.href, `wss://${STRAIGHT}/rax/play?room=x&protocol=rax-6&country=US`);
    assert.equal(new URL(s.url).host, host);
    s.dispatchEvent(new Event('open')); s.close();
  }
});

test('every other page and every other server keeps the address it was given', () => {
  for (const [host, to] of [['localhost:8888'], ['aesthetic.computer'], ['rax.ac.example.com'], ['rax.ac', 'nj.rax.ac']])
    assert.equal(open(host, to).to.host, to || host);
});

test('when the straight road does not open, the edge is next, and the road is tried again later', (t) => {
  t.mock.timers.enable({ apis: ['setTimeout'] });
  const hung = open('rax.ac');
  assert.equal(hung.to.host, STRAIGHT);
  t.mock.timers.tick(4001);
  assert.ok(hung.closed, 'a socket that never answers is let go');
  assert.equal(open('rax.ac').to.host, 'rax.ac');
  at += 30001;
  const back = open('rax.ac');
  assert.equal(back.to.host, STRAIGHT);
  back.dispatchEvent(new Event('open'));
  t.mock.timers.tick(60000);
  assert.ok(!back.closed, 'an open one is left alone');
  back.close(); // (a drop in play is not a road that is shut)
  assert.equal(open('rax.ac').to.host, STRAIGHT);
});
