// The ordered socket owns this peer and carries every command. The data channel
// can deliver a copy early. Neither its loss nor negotiation delays gameplay.
export function movementChannel(socket, onState, Peer = globalThis.RTCPeerConnection) {
  let peer, channel, closed = false;
  let previous, previousEpoch;
  const counts = { sent: 0, received: 0 };
  function close() {
    closed = true;
    peer?.close();
    peer = channel = null;
  }
  return {
    async offer(sdp) {
      if (closed || peer || !Peer) return;
      try {
        const pc = peer = new Peer({ iceServers: [] });
        pc.ondatachannel = ({ channel: dc }) => {
          if (closed || channel || dc.label !== 'rax-movement' || dc.ordered || dc.maxRetransmits !== 0) {
            dc.close();
            return;
          }
          channel = dc;
          dc.onmessage = ({ data }) => {
            if (closed || typeof data !== 'string' || data.length > 8192) return;
            let state;
            try { state = JSON.parse(data); } catch { return; }
            if (state && onState(state)) counts.received++;
          };
        };
        await pc.setRemoteDescription({ type: 'offer', sdp });
        await pc.setLocalDescription(await pc.createAnswer());
        if (!closed && socket.readyState === 1)
          socket.send(JSON.stringify({ type: 'movement-answer', sdp: pc.localDescription.sdp }));
      } catch { close(); }
    },
    input(epoch, room, commands, seen) {
      if (closed || channel?.readyState !== 'open' || channel.bufferedAmount > 4096) return;
      const pack = batch => JSON.stringify({ type: 'input', epoch, in: room, seen, commands: batch });
      let text = pack(commands);
      if (previousEpoch === epoch && previous?.seq === commands[0].seq - 1 && commands.length < 12) {
        const redundant = pack([previous, ...commands]);
        if (redundant.length <= 1200) text = redundant;
      }
      previous = commands.at(-1);
      previousEpoch = epoch;
      if (text.length > 1200) return;
      try { channel.send(text); counts.sent++; } catch { close(); }
    },
    status: () => ({ open: channel?.readyState === 'open', ...counts }),
    close,
  };
}
