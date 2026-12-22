// A Wi-Fi change can strand an OPEN socket indefinitely. Only a fresh room
// snapshot proves the game is back. HTTP and browser events are hints.
import { SIGNAL, retryIn } from './no-signal.mjs';

const quietMs = 3000, replaceMs = 6000;
const acHealth = 'https://aesthetic.computer/api/health';
// The asset CDN is separate from Lith. HEAD never downloads the artwork.
const edge = 'https://assets.aesthetic.computer/rax/og/rax-steam-9c87c673.png';
const options = { cache:'no-store', credentials:'omit', referrerPolicy:'no-referrer', redirect:'error' };

// A positive browser hint only means a network interface is up. Look for
// a real reply. A failing HTTP service still proves the internet works.
export async function reachability(request, signal) {
  const start = performance.now();
  // Leave time for the independent edge check even if Lith never replies.
  const ac = new AbortController();
  const cancel = () => ac.abort();
  const timeout = setTimeout(cancel, 2000);
  signal?.addEventListener('abort', cancel, {once:true});
  let response;
  try {
    response = await request(acHealth, { ...options, signal:ac.signal });
    if (response.ok && (await response.json())?.service === 'lith')
      return { internet:'online', ac:'online', ms:Math.round(performance.now()-start) };
  } catch { /* A captive portal may return HTML. */ }
  finally {
    clearTimeout(timeout);
    signal?.removeEventListener('abort', cancel);
  }
  if (response) return { internet:'online', ac:'unavailable' };
  try {
    signal?.throwIfAborted();
    await request(edge, { ...options, method:'HEAD', signal });
    return { internet:'online', ac:'no reply' };
  } catch { return { internet:'no reply', ac:'no reply' }; }
}

export class RoomRecovery {
  constructor({ health, rejoin, log, paused = () => false, restarting = () => false,
    request = (...args) => fetch(...args), now = () => performance.now() }) {
    Object.assign(this, { health, rejoin, log, paused, restarting, request, now });
    this.stop();
  }

  cancelRetry() {
    clearTimeout(this.timer);
    this.retryAt = null;
    this.check?.abort();
    this.check = null;
  }
  stop() {
    this.expire = null;
    this.clearOutage();
  }
  clearOutage() {
    this.cancelRetry();
    clearTimeout(this.linkTimer);
    this.probe?.abort();
    this.probe = this.links = null;
    this.down = false;
    this.tries = 0;
  }
  // Keep the status visible through repeated failures and slow handshakes.
  watch(expire) {
    this.cancelRetry();
    this.expire = expire;
    this.started = this.now();
    this.last = null;
    this.timer = setTimeout(() => this.inspect(), SIGNAL.stuck);
  }
  picture(at, lag = 0) {
    if (!this.expire) return;
    // A growing backlog must not reset the watchdog. Keep the last
    // current picture's deadline while another route is being checked.
    if (lag >= 1000) return;
    if (this.last === null || this.down) {
      this.clearOutage();
      this.timer = setTimeout(() => this.inspect(), quietMs);
    }
    this.last = at;
  }
  inspect(waking = false) {
    clearTimeout(this.timer);
    const age = this.now() - (this.last ?? this.started);
    if (this.paused()) {
      this.timer = setTimeout(() => this.inspect(), 1000);
      return;
    }
    const limit = this.last === null ? SIGNAL.stuck : replaceMs;
    if (age >= limit || (waking && age >= quietMs)) {
      this.log('room timed out', { bad:true });
      this.expire();
      return;
    }
    if (!this.down && this.last !== null && age >= quietMs) {
      this.log('no word from the server for 3 s', { bad:true });
      this.down = true;
      this.checkLinks();
    }
    const next = this.down || this.last === null ? limit : quietMs;
    this.timer = setTimeout(() => this.inspect(), Math.ceil(next-age));
  }
  lost(soon = false) {
    this.cancelRetry();
    this.expire = null;
    this.down = true;
    this.checkLinks();
    // A restart may keep answering health while immediately refusing play.
    // Retry the first drop or a long timeout now, then back off quick refusals.
    this.schedule(soon && (!this.tries || this.now() - this.started >= quietMs));
  }
  schedule(soon) {
    const delay = soon ? 0 : retryIn(this.tries, Math.random, this.restarting());
    this.retryAt = this.now() + delay;
    this.timer = setTimeout(() => this.ask(), delay);
  }
  async ask() {
    this.retryAt = null;
    const controller = this.check = new AbortController();
    const timeout = setTimeout(() => controller.abort(), 4000);
    let info;
    this.tries++;
    try {
      const response = await this.request(this.health, { cache:'no-store', signal:controller.signal });
      if (!response.ok) throw Error('HTTP ' + response.status);
      info = await response.json();
      if (info?.name !== 'rax') throw Error('invalid health response');
    } catch (error) {
      if (this.check !== controller) return;
      info = null;
      this.log('server unreachable: ' + String(error.message).slice(0,40), { bad:true });
    } finally { clearTimeout(timeout); }
    if (this.check !== controller) return;
    if (info) this.log('server up: ' + String(info.revision || '').slice(0,10), { good:true });
    // An HTTP failure alone must not lock a working play socket out forever.
    if (info || this.tries % 3 === 0) {
      try {
        await this.rejoin(info, () => this.check === controller);
        return;
      } catch (error) {
        this.log('rejoin failed: ' + String(error.message).slice(0,40), { bad:true });
      }
    }
    if (this.check === controller) {
      this.check = null;
      this.schedule(false);
    }
  }
  wake() {
    if (this.links) this.checkLinks(true);
    if (this.expire) this.inspect(true);
    else if (this.down) {
      this.cancelRetry();
      this.schedule(true);
    }
  }
  // Link measurements are independent of the retry timer. A slow or
  // unreachable AC must never delay joining a reachable room.
  checkLinks(refresh = false) {
    if (this.links && !refresh) return;
    clearTimeout(this.linkTimer);
    this.probe?.abort();
    this.probe = null;
    if (globalThis.navigator?.onLine === false) {
      this.links = { internet:'offline', ac:'waiting' };
    } else {
      if (!this.links || this.links.internet === 'offline')
        this.links = { internet:'checking', ac:'checking' };
      const controller = this.probe = new AbortController();
      const timeout = setTimeout(() => controller.abort(), 3500);
      reachability(this.request, controller.signal).then(result => {
        clearTimeout(timeout);
        if (this.probe === controller) this.links = result;
      });
    }
    this.linkTimer = setTimeout(() => this.checkLinks(true), 6000);
  }
}
