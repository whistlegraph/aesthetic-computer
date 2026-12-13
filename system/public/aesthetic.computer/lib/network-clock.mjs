// A monotonic local epoch lets the network and the audio output timestamp use
// the same timebase even when the operating system adjusts its wall clock.
export const monotonicEpoch = () => performance.timeOrigin + performance.now();

export function createNetworkClock(localEpoch = monotonicEpoch) {
  const readings = [];
  let offset = 0, sharedOffset;
  return {
    now: () => localEpoch() + (sharedOffset ?? offset),
    localTime: utc => utc - (sharedOffset ?? offset),
    get inherited() { return sharedOffset !== undefined; },
    inherit(value) { if (Number.isFinite(value)) sharedOffset = value; },
    observe(sent, received, serverTime) {
      const rtt = received - sent;
      if (!Number.isFinite(rtt) || rtt < 0 || !Number.isFinite(serverTime)) return;
      readings.push({rtt, offset: serverTime - (sent + rtt / 2)});
      if (readings.length > 8) readings.shift();
      offset = readings.reduce((a, b) => b.rtt < a.rtt ? b : a).offset;
    },
  };
}
