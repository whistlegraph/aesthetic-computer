import { easePose } from './facecam-pose.mjs';

// One signed hundredth per control. The order is the wire format. Nothing
// else from the tracker, including any future fields, can cross this boundary.
const controls = [
  ['yaw',-73,73], ['pitch',-48,48], ['roll',-58,58],
  ['left',0,100], ['right',0,100], ['gazeX',-100,100], ['gazeY',-100,100],
  ['brow',-100,100], ['jaw',0,100], ['smile',-100,100], ['pucker',0,100],
  ['bodyYaw',-68,68], ['bodyRoll',-42,42], ['lean',-100,100], ['shrug',-25,100],
];
const FRESH_MS = 600;

export function packPose(pose) {
  return controls.map(([key,lo,hi]) => Math.max(lo, Math.min(hi, Math.round(pose[key]*100))));
}

export function validPose(values) {
  return Array.isArray(values) && values.length === controls.length &&
    controls.every(([,lo,hi],i) => Number.isInteger(values[i]) && values[i] >= lo && values[i] <= hi);
}

// The live overlay is separate from snapshots, tapes and the world. Match
// both seat and handle so a replacement player never inherits an expression.
export function livePuppets() {
  const feeds = new Map();
  const present = (feed,members) => members.find(m => m.seat === feed.seat && m.handle === feed.handle && !m.idle);
  function prune(members, now) {
    for (const [seat,feed] of feeds)
      if (now-feed.at > FRESH_MS || !present(feed,members)) feeds.delete(seat);
  }
  function receive(data, members, now) {
    const {seat,handle,pose} = data;
    if (pose === null) {
      if (feeds.get(seat)?.handle === handle) feeds.delete(seat);
      return;
    }
    if (!Number.isInteger(seat) || seat < 0 || !handle || !validPose(pose) || !present(data,members)) return;
    const target = Object.fromEntries(controls.map(([key],i) => [key,pose[i]/100]));
    const old = feeds.get(seat);
    if (old?.handle === handle && now-old.at <= FRESH_MS) Object.assign(old,{target, at:now});
    else feeds.set(seat,{seat,handle,pose:{...target},target,at:now,last:now});
  }
  function frame(members, now, subject) {
    if (!feeds.size) return null;
    prune(members,now);
    const feed = feeds.get(subject) ?? feeds.values().next().value;
    if (!feed) return null;
    easePose(feed.pose,feed.target,Math.max(0,now-feed.last));
    feed.last = now;
    return {state:'remote', pose:feed.pose, look:present(feed,members)};
  }
  return {receive, frame, prune, clear:() => feeds.clear()};
}
