// The ordered socket carries every command throughout negotiation and recovery.
// Each request has its own generation so late offers and callbacks die with it.
import { movementStandby } from './movement-standby.mjs';
import { BODY_PACKET_VERSION, decodeBodyPacket } from './body-packet.mjs';

const encoder = new TextEncoder();
const fits = (text, limit = 1200) => text.length <= limit &&
  (text.length * 3 <= limit || encoder.encode(text).length <= limit);
const RETRY_MS = [3000, 8000, 20000, 60000];
// Omit only defaults that the server restores in net.mjs command().
// An explicit jumpPressed:false and zero volume both carry information.
export function compactCommand({ buttons, use, drop, duck, bike, fire, chalk, ...c }) {
  if (buttons) c.buttons = buttons;
  if (use) c.use = use;
  if (drop) c.drop = drop;
  if (duck) c.duck = duck;
  if (bike) c.bike = bike;
  if (fire) c.fire = fire;
  if (chalk) c.chalk = chalk;
  return c;
}
export function movementChannel(socket, onState, Peer = globalThis.RTCPeerConnection, { Socket = globalThis.WebSocket, singleProbe = false, onEcho } = {}) {
  let peer, channel, timer, disconnected, previous, previousEpoch, previousRoom;
  let state = 'idle', reason, attempt = 0, failures = 0, opens = 0, seated = false;
  const counts = { sent: 0, received: 0, repairs: 0, backupSent: 0, backupReceived: 0, packedIn: 0 };
  // A proxied artwork may have no UDP route. A seat change on the same
  // socket cannot fix that. Retry signaling errors and previously open paths.
  const unreachable = () => singleProbe && !opens && (reason === 'timeout' || reason === 'ice-failed');
  const standby = movementStandby(socket, (packet, ws) => {
    if (packet.movementAck !== undefined) receipt(packet, ws);
    else if (onState(packet, 'backup')) counts.backupReceived++;
  }, Socket);
  let recoveryEpoch = 0, lastTry = -Infinity, lastChange = -Infinity;
  let path, pathEpoch, pathRoom, cursor = 0, feedback = 0, feedbackAt, lastActive, lastSent, repair;
  function resetPath() {
    path = repair = feedbackAt = lastActive = lastSent = undefined;
    cursor = feedback = 0;
  }
  // A receipt describes a contiguous input prefix. Only the authoritative
  // simulation state can retire pending commands or move a player.
  function receipt(packet, from) {
    if (path !== from || packet.epoch !== pathEpoch || packet.room !== pathRoom ||
        !Number.isSafeInteger(packet.movementAck) || packet.movementAck < feedback ||
        packet.movementAck > cursor) return;
    feedbackAt = performance.now();
    feedback = packet.movementAck;
    repair = packet.missing && feedback < cursor ? feedback + 1 : undefined;
    if (from === channel) standby.start(0);
  }
  // A working socket proves nothing about the other path. Allow a fresh
  // negotiation when a network returns, even after the timed retries ran out.
  function networkChanged() {
    const now = performance.now();
    if (unreachable() || !seated || !Peer || !['retry', 'fallback'].includes(state) ||
        now - lastTry < 3000 || now - lastChange < 60000) return;
    lastChange = now;
    failures = 0;
    clearTimeout(timer);
    request();
  }
  globalThis.addEventListener?.('online', networkChanged);
  globalThis.navigator?.connection?.addEventListener?.('change', networkChanged);
  function release() {
    clearTimeout(timer);
    clearTimeout(disconnected);
    timer = disconnected = undefined;
    resetPath();
    const old = peer;
    peer = channel = previous = previousEpoch = previousRoom = null;
    old?.close();
  }
  function close() {
    state = 'closed';
    globalThis.removeEventListener?.('online', networkChanged);
    globalThis.navigator?.connection?.removeEventListener?.('change', networkChanged);
    standby.start(0);
    release();
  }
  function fail(why) {
    if (state === 'closed' || state === 'retry' || state === 'fallback') return;
    release();
    reason = why;
    standby.start(recoveryEpoch, true);
    if (socket.readyState !== 1) return close();
    if (unreachable() || why === 'ineligible' || failures >= RETRY_MS.length) {
      state = 'fallback';
      return;
    }
    state = 'retry';
    timer = setTimeout(request, RETRY_MS[failures++]);
  }
  function request() {
    if (state === 'closed' || socket.readyState !== 1) return close();
    if (!Peer) { state = 'unsupported'; return; }
    lastTry = performance.now();
    state = 'requesting';
    timer = setTimeout(() => fail('no-offer'), 15000);
    try { socket.send(JSON.stringify({ type: 'movement-open', attempt: ++attempt, bodyPacket: BODY_PACKET_VERSION, feedback: 1 })); }
    catch { fail('signaling'); }
  }
  return {
    ticket: standby.ticket,
    networkChanged,
    waitForSeat() {
      if (state === 'closed') return;
      seated = false;
      recoveryEpoch = 0;
      standby.start(0);
      release();
      state = 'idle';
    },
    start(isSeated, epoch = 0) {
      if (state === 'closed') return;
      recoveryEpoch = isSeated ? epoch : 0;
      standby.start(recoveryEpoch);
      resetPath();
      const promoted = isSeated && !seated;
      seated = isSeated;
      if (unreachable()) { state = 'fallback'; return; }
      if (state === 'idle' || (promoted && (state === 'fallback' || state === 'retry'))) {
        clearTimeout(timer);
        failures = 0;
        request();
      }
    },
    unavailable(id, why) {
      if (id !== attempt || !['requesting', 'negotiating', 'open'].includes(state)) return;
      // A denial for the spectator seat may arrive after the promotion.
      fail(why === 'ineligible' && seated ? 'not-ready' : why);
    },
    async offer(sdp, id) {
      // Untagged offers are supported for the first handshake with an older server.
      if (!Peer || (id == null ? attempt > 1 : id !== attempt) ||
          !(state === 'requesting' || (state === 'idle' && id == null))) return;
      clearTimeout(timer);
      state = 'negotiating';
      timer = setTimeout(() => fail('timeout'), 15000);
      let pc;
      try {
        pc = peer = new Peer({ iceServers: [] });
        pc.onconnectionstatechange = pc.oniceconnectionstatechange = () => {
          if (peer !== pc) return;
          const states = [pc.connectionState, pc.iceConnectionState];
          if (states.includes('failed')) return fail('ice-failed');
          if (states.includes('closed')) return fail('peer-closed');
          if (states.includes('disconnected')) {
            disconnected ??= setTimeout(() => fail('disconnected'), 5000);
          } else {
            clearTimeout(disconnected);
            disconnected = undefined;
          }
        };
        pc.ondatachannel = ({ channel: dc }) => {
          if (peer !== pc || channel || dc.label !== 'rax-movement' || dc.ordered || dc.maxRetransmits !== 0) {
            dc.close();
            return;
          }
          dc.binaryType = 'arraybuffer';
          channel = dc;
          dc.onopen = () => {
            if (channel !== dc || state === 'open') return;
            clearTimeout(timer);
            state = 'open';
            // Readiness can race sign-in. Keep only actual channel failures.
            if (reason === 'ineligible' || reason === 'not-ready') reason = undefined;
            opens++;
            // A flapping connection must not reset its own retry budget.
            timer = setTimeout(() => { failures = 0; }, 30000);
          };
          dc.onclose = () => { if (channel === dc) fail('channel-closed'); };
          dc.onerror = () => { if (channel === dc) fail('channel-error'); };
          dc.onmessage = ({ data }) => {
            if (channel !== dc) return;
            let packet;
            if (typeof data === 'string') {
              if (data.length > 8192) return;
              try { packet = JSON.parse(data); } catch { return; }
            } else packet = decodeBodyPacket(data);
            if (packet?.movementAck !== undefined) {
              // 🕰️ The receipt hands back the stamp of the datagram it answers, with the room's clock: a round trip on the lane that waits behind nothing.
              if (Number.isFinite(packet.at) && Number.isFinite(packet.utc)) onEcho?.(packet, performance.now());
              return receipt(packet, dc);
            }
            if (packet?.bodies && typeof data !== 'string') counts.packedIn++;
            if (packet && onState(packet, 'udp')) counts.received++;
          };
          if (dc.readyState === 'open') dc.onopen();
        };
        await pc.setRemoteDescription({ type: 'offer', sdp });
        if (peer !== pc) return;
        const answer = await pc.createAnswer();
        if (peer !== pc) return;
        await pc.setLocalDescription(answer);
        if (peer !== pc) return;
        if (socket.readyState !== 1) return close();
        socket.send(JSON.stringify({ type: 'movement-answer', attempt: id, sdp: pc.localDescription.sdp }));
      } catch { if (!pc || peer === pc) fail('negotiation'); }
    },
    input(epoch, room, commands, seen) {
      const contiguous = previousEpoch === epoch && previousRoom === room && previous?.at(-1)?.seq === commands[0].seq - 1;
      if (channel?.readyState !== 'open') {
        // While ICE connects, some ordered commands are still in flight.
        // Let the first datagram bridge that gap without advancing time.
        if (state === 'requesting' || state === 'negotiating') {
          previous = contiguous ? previous.concat(commands).slice(-11) : commands;
          previousRoom = room;
          previousEpoch = epoch;
        }
        return;
      }
      if (channel.bufferedAmount > 4096) return 0;
      // (`at`: when this datagram left, on this page's clock, for the server's receipt to hand back: connection.mjs echo.)
      // Keep the tenth-millisecond stamp at or before an immediate echo.
      const at = Math.floor(performance.now() * 10) / 10;
      const pack = batch => JSON.stringify({ type: 'input', epoch, in: room, seen, at, commands: batch });
      // A 30 FPS client typically sends two ticks together. Repeat the
      // preceding batch if it fits. Split an oversized fresh batch so
      // detailed paint or held controls cannot strand the following ticks.
      let text;
      if (contiguous && commands.length < 12) {
        const last = previous.length + commands.length <= 12 ? previous : previous.slice(commands.length - 12);
        text = pack(last.concat(commands));
        if (!fits(text) && last.length > 1) text = pack([last.at(-1), ...commands]);
      }
      if (!text || !fits(text)) text = pack(commands);
      while (!fits(text) && commands.length > 1) {
        commands = commands.slice(0, Math.ceil(commands.length / 2));
        text = pack(commands);
      }
      if (!fits(text)) return 0;
      try { channel.send(text); counts.sent++; } catch { fail('send'); return 0; }
      previous = commands;
      previousRoom = room;
      previousEpoch = epoch;
      return commands.length;
    },
    // Independent of the main socket's write cursor. On opening a path
    // mid-stall, start at the oldest unacknowledged command, in order.
    flush(epoch, room, pending, seen, timing) {
      if (!pending.length || state === 'closed' || socket.readyState !== 1) return;
      const udp = channel?.readyState === 'open';
      const active = udp ? channel : standby.current();
      if (!active) return;
      if (path !== active || pathEpoch !== epoch || pathRoom !== room) {
        resetPath();
        path = active;
        pathEpoch = epoch;
        pathRoom = room;
      }
      const now = performance.now();
      if (!udp && socket.bufferedAmount < 8192 && repair === undefined) {
        // A steady high RTT leaves more commands in flight. Allow a round
        // trip plus four ticks unless snapshots themselves have stopped.
        const stale = timing?.lastSnapshot != null && now - timing.lastSnapshot >= 125;
        const normal = Math.ceil((timing?.rtt || 0) * 60 / 1000);
        const trigger = stale ? 4 : Math.max(8, Math.min(40, normal + 4));
        if (pending.length < trigger) return;
      }
      if (repair !== undefined) {
        if (repair >= pending[0].seq && repair <= cursor) {
          cursor = repair - 1;
          counts.repairs++;
        }
        repair = undefined;
      }
      let index = pending.findIndex(c => c.seq > cursor);
      // At the pending limit there may be no new tick to send. Refresh
      // the latest input so a missed correction cannot leave us stranded.
      if (index < 0 && pending.length >= 8 && now - lastSent >= 200) index = pending.length - 1;
      if (index < 0) return;
      if (udp && epoch === recoveryEpoch) {
        // Delivered input can stay pending until the next simulation snapshot.
        // Only count attempts to send, including probes and blocked writes.
        if (lastActive === undefined || now - lastActive > 500) feedbackAt = now;
        lastActive = now;
        if (now - feedbackAt > 2500) return fail('no-feedback');
      }
      for (let i = 0; i < 2 && index < pending.length; i++) {
        const batch = pending.slice(index, index + 12).map(compactCommand);
        if (udp) {
          const n = this.input(epoch, room, batch, seen);
          if (!n) return;
          index += n;
        } else {
          if (active.bufferedAmount > 4096) return;
          let text = JSON.stringify({ type: 'input', epoch, in: room, seen, commands: batch });
          while (batch.length > 1 && !fits(text, 8192)) {
            batch.pop();
            text = JSON.stringify({ type: 'input', epoch, in: room, seen, commands: batch });
          }
          if (!fits(text, 8192)) return;
          try { active.send(text); }
          catch { standby.retry(); return; }
          counts.backupSent++;
          index += batch.length;
        }
        lastSent = now;
        cursor = pending[index - 1].seq;
      }
    },
    status: () => ({ open: channel?.readyState === 'open', backup: !!standby.current(), ...counts,
      rtcState: state, rtcReason: reason, rtcAttempts: attempt, rtcOpens: opens }),
    close,
  };
}
