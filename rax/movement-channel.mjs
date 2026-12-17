// The ordered socket carries every command throughout negotiation and recovery.
// Each request has its own generation so late offers and callbacks die with it.
import { BODY_PACKET_VERSION, decodeBodyPacket } from './body-packet.mjs';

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
export function movementChannel(socket, onState, Peer = globalThis.RTCPeerConnection) {
  let peer, channel, timer, disconnected, previous, previousEpoch, previousRoom;
  let state = 'idle', reason, attempt = 0, failures = 0, opens = 0, seated = false;
  const counts = { sent: 0, received: 0 };
  function release() {
    clearTimeout(timer);
    clearTimeout(disconnected);
    timer = disconnected = undefined;
    const old = peer;
    peer = channel = previous = previousEpoch = previousRoom = null;
    old?.close();
  }
  function close() {
    state = 'closed';
    release();
  }
  function fail(why) {
    if (state === 'closed' || state === 'retry' || state === 'fallback') return;
    release();
    reason = why;
    if (socket.readyState !== 1) return close();
    if (why === 'ineligible' || failures >= RETRY_MS.length) {
      state = 'fallback';
      return;
    }
    state = 'retry';
    timer = setTimeout(request, RETRY_MS[failures++]);
  }
  function request() {
    if (state === 'closed' || socket.readyState !== 1) return close();
    if (!Peer) { state = 'unsupported'; return; }
    state = 'requesting';
    timer = setTimeout(() => fail('no-offer'), 15000);
    try { socket.send(JSON.stringify({ type: 'movement-open', attempt: ++attempt, bodyPacket: BODY_PACKET_VERSION })); }
    catch { fail('signaling'); }
  }
  return {
    start(isSeated) {
      const promoted = isSeated && !seated;
      seated = isSeated;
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
            if (reason === 'ineligible') reason = undefined; // (refused before the seat came, not a failure of the lane; a real one, why it last dropped, stays)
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
            if (packet && onState(packet)) counts.received++;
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
      if (channel.bufferedAmount > 4096) return;
      const pack = batch => JSON.stringify({ type: 'input', epoch, in: room, seen, commands: batch });
      // A 30 FPS client typically sends two ticks together. Repeat the
      // previous packet's commands so one lost datagram leaves no gap.
      let text;
      if (contiguous && commands.length < 12) {
        const last = previous.length + commands.length <= 12 ? previous : previous.slice(commands.length - 12);
        text = pack(last.concat(commands));
        if (text.length > 1200 && last.length > 1) text = pack([last.at(-1), ...commands]);
      }
      previous = commands;
      previousRoom = room;
      previousEpoch = epoch;
      if (!text || text.length > 1200) text = pack(commands);
      if (text.length > 1200) return;
      try { channel.send(text); counts.sent++; } catch { fail('send'); }
    },
    status: () => ({ open: channel?.readyState === 'open', ...counts, rtcState: state, rtcReason: reason, rtcAttempts: attempt, rtcOpens: opens }),
    close,
  };
}
