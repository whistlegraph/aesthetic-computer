// Server-authoritative WebRTC negotiated on the player's existing /play socket.
const peerOptions = () => ({
  iceLite: true, iceServers: [], iceUseDefaultStunServer: false, icePortRange: [21000, 21127], maxMessageSize: 8192,
  ...(process.env.RAX_RTC_BIND && { iceInterfaceAddresses: { udp4: process.env.RAX_RTC_BIND }, iceUseIpv6: false }),
  iceAdditionalHostAddresses: process.env.RAX_RTC_ADDRESS ? [process.env.RAX_RTC_ADDRESS] : [],
});

// 🔥 Made ready before anybody plays (2026-12-19). The first lane after a restart loaded the library, made the process's one
// DTLS certificate and set up its first peer on the game's thread, as the whole room rejoined: one `movement-open` held the
// loop 136 ms on lith, with 300 ms stops beside it. A lane after the first is about 5 ms. So the server does all three once,
// as it starts: a peer that offers and is closed. Resolves with what it took, in ms.
export async function warmMovementPeer() {
  const began = performance.now();
  const { RTCPeerConnection, RTCDtlsTransport } = await import('werift');
  await RTCDtlsTransport?.SetupCertificate?.();
  const peer = new RTCPeerConnection(peerOptions());
  try {
    peer.createDataChannel('rax-movement', { ordered: false, maxRetransmits: 0 });
    await peer.setLocalDescription(await peer.createOffer());
  } finally {
    await peer.close().catch(() => {});
  }
  return performance.now() - began;
}

export async function movementPeer({ offer, input, closed, onEnd }) {
  const { RTCPeerConnection } = await import('werift');
  if (closed()) return;
  const peer = new RTCPeerConnection(peerOptions());
  // Shared payload budget for corrections, bodies and balls, in bytes
  // per second. Optional flight updates leave headroom for the next tick.
  const rate = 24 * 1024, burst = 7000;
  let credit = burst, budgetAt = performance.now();
  const counts = { sent: 0, dropped: 0, bytes: 0 };
  let ended = false, answered = false;
  const timeout = setTimeout(() => close('timeout'), 12000);
  timeout.unref?.();
  function close(reason = 'peer-closed') {
    if (ended) return;
    ended = true;
    clearTimeout(timeout);
    void peer.close().catch(() => {});
    onEnd?.(reason);
  }
  try {
    const dc = peer.createDataChannel('rax-movement', { ordered: false, maxRetransmits: 0 });
    dc.onopen = () => clearTimeout(timeout);
    dc.onclose = () => close('channel-closed');
    dc.onerror = () => close('channel-error');
    peer.connectionStateChange.subscribe(state => { if (state === 'failed') close('ice-failed'); });
    dc.onmessage = ({ data }) => {
      if (!ended && !closed() && typeof data === 'string' && data.length <= 1200) input(data);
    };
    await peer.setLocalDescription(await peer.createOffer());
    if (ended || closed()) { close(); return; }
    // Werift 0.29 puts ice-lite under m=application. Firefox needs it at
    // session scope (RFC 8839 §5.3) to take the controlling ICE role.
    const sdp = peer.localDescription.sdp.replace(/^a=ice-lite\r?\n/gm, '');
    offer(sdp.replace(/^m=/m, 'a=ice-lite\r\nm='));
    return {
      answer(sdp) {
        if (ended || answered || typeof sdp !== 'string' || sdp.length > 7000) return;
        answered = true;
        // ICE learns the browser's return address from its connectivity checks.
        const passive = sdp.split(/\r?\n/).filter(line => !/^a=(candidate:|remote-candidates:)/i.test(line)).join('\r\n');
        void peer.setRemoteDescription({ type: 'answer', sdp: passive }).catch(() => close('answer'));
      },
      ready: () => !ended && dc.readyState === 'open' && dc.bufferedAmount < 8192,
      send(text, reserve = 0) {
        const bytes = Buffer.byteLength(text), now = performance.now();
        credit = Math.min(burst, credit + (now - budgetAt) * rate / 1000);
        budgetAt = now;
        if (ended) return;
        if (bytes + reserve > credit) { counts.dropped++; return; }
        credit -= bytes;
        try { dc.send(text); counts.sent++; counts.bytes += bytes; } catch { close('send'); }
      },
      // What went out since the last asking, and what the budget held back (rax/wire.mjs).
      // 📦 A whole snapshot, every tick, ahead of the socket (geckos-style): newest wins on the page, so a lost one is
      // only replaced 16 ms later. Outside the budget above; the channel's own queue is the limit, and a full one drops it.
      snapshot(text) {
        if (ended || dc.readyState !== 'open' || dc.bufferedAmount > 4096) { counts.dropped++; return; }
        try { dc.send(text); counts.sent++; counts.bytes += Buffer.byteLength(text); } catch { close('send'); }
      },
      take() {
        const taken = { ...counts };
        counts.sent = counts.dropped = counts.bytes = 0;
        return taken;
      },
      close,
    };
  } catch (error) { close('server'); throw error; }
}
