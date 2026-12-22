import { studioNames } from './studio-platforms.mjs';

// Keep status and controls out of the room chat and the spectator camera.
const labels = new Map(Object.entries({
  offline: 'offline', armed: 'auto', paused: 'paused', test: 'test ready',
  'test-playing': 'test playing', starting: 'starting', checking: 'checking',
  center: 'preview  /tiktok center', unknown: 'unverified', ending: 'leaving',
  'checking-end': 'checking end', 'still-live': 'LIVE  /tiktok center', 'check-end': 'check end in Center',
  ended: 'stopped', limit: 'time limit', busy: 'busy', error: 'check feed',
  arming: 'Auto start', ordering: 'Requesting GPU', booting: 'Booting GPU',
  preparing: 'GPU setup', camera: 'Loading Rax', encoding: 'Testing video',
  releasing: 'Releasing GPU', cleanup: 'Check GPU bill', unavailable: 'GPU unavailable',
}));
const directions = new Map(Object.entries({
  off: 'chat off', waiting: 'chat ...', incoming: 'chat in', both: 'chat both', lost: 'chat lost',
}));

// These steps advance on acknowledgements, not an estimated boot time.
const steps = new Map([['arming',0],['starting',0],['ordering',1],['booting',1],['preparing',1],
  ['camera',2],['encoding',2],['checking',3]]);
const elapsedText = n => Math.floor(n / 60) + ':' + String(n % 60).padStart(2,'0');
const choiceText = {on:'Resume auto', off:'Stop and pause', center:'Open LIVE Center'};

export function tiktokBadge(phase, chat, gpu, quality) {
  const live = phase === 'live';
  const step = gpu && steps.get(phase);
  const preparing = step !== undefined;
  let text = live ? 'LIVE  ' + (directions.get(chat) || 'chat lost') : labels.get(phase) || 'unverified';
  if (gpu) {
    if (phase === 'starting') text = 'Checking relay';
    if (phase === 'checking') text = 'Checking TikTok';
    if (phase === 'center') text = 'Preview';
    if (phase === 'ending') text = 'Stopping';
    if (phase === 'error') text = 'Camera failed';
  }
  const color = live || phase === 'still-live' || phase === 'cleanup' ? 0xff637b : phase === 'armed' ? 0x6ef6df :
    ['offline', 'paused', 'ended'].includes(phase) ? 0xc3ccda : 0xffdc76;
  const action = ['paused','error','ended','limit','busy','unavailable'].includes(phase) ? 'on' :
    ['offline','checking-end','still-live','check-end','releasing','cleanup'].includes(phase) ? null : 'off';
  const badge = { text, color, action };
  if (quality) {
    const audio = {ok:'Audio OK', quiet:'Quiet', gap:'Audio gap', peak:'Audio peak'};
    badge.health = quality.fps + ' fps  ' + audio[quality.audio];
    badge.warning = quality.fps < 27 || quality.audio === 'gap' || quality.audio === 'peak';
  }
  if (!gpu) return badge;
  const center = (phase === 'center' || phase === 'unknown') && gpu.remaining !== undefined;
  const timer = center ? elapsedText(gpu.remaining) + ' left' : gpu.remaining !== undefined ? gpu.remaining + 's' :
    preparing || phase === 'releasing' ? elapsedText(gpu.elapsed) : '';
  // Compute estimate only. DigitalOcean bills a minimum minute for the RTX.
  const price = gpu.billed === undefined ? '$0.76/hr' :
    'est $' + (Math.max(60,gpu.billed) * 0.76 / 3600).toFixed(2);
  return { ...badge, timer, step, cancel:preparing, center,
    left:center ? gpu.remaining : undefined, detail:'RTX 4000  ' + price };
}

const platforms = Object.entries(studioNames);
export function liveBadges(studio) {
  const channels = [];
  for (const [platform, name] of platforms) {
    if (!Object.hasOwn(studio, platform)) continue;
    const count = studio[platform];
    const value = count === null ? null : count < 10000 ? String(count) :
      count < 1000000 ? Math.floor(count / 1000) + 'K' : Math.floor(count / 1000000) + 'M';
    channels.push({ platform, value, label: name + (count === null ? ' live, viewer count unavailable' :
      ' ' + count + (count === 1 ? ' viewer' : ' viewers')) });
  }
  return channels.length ? {channels, text:'Live. ' + channels.map(c => c.label).join('. ')} : null;
}

export function tiktokPanel({ eligible, viewer = () => false, send, announce, openCenter, camera = () => [], now = Date.now }) {
  let badge = null, until = 0, helpUntil = 0;
  let passive = false, fallback;
  function display(next) {
    if (next && !next.channels && helpUntil > now()) {
      const choices = next.center ? ['off'] : next.action && !next.cancel ? [next.action, 'center'] : ['center'];
      const buttons = choices.map(c => choiceText[c]);
      next = { ...next, choices, buttons, hint: choices.map((c,i) => buttons[i] + ' with /tiktok ' + c).join('. ') };
    }
    // An elapsed clock should never cause a screen reader to speak every second.
    if (badge?.text !== next?.text || badge?.hint !== next?.hint || !!badge?.warning !== !!next?.warning) {
      const countdown = next?.text === 'Auto start' ? ' in ' + next.timer : '';
      const cancel = next?.center ? ' ' + next.timer + ' to confirm in /tiktok center.' :
        next?.cancel ? ' Cancel with /tiktok off.' : '';
      const detail = next?.detail && next?.hint ? ' ' + next.detail + '.' : '';
      const health = next?.health && (next.hint || next.warning) ? ' ' + next.health + '.' : '';
      announce(next?.channels ? next.text : next ? 'TikTok ' + next.text + countdown + '.' + cancel + health + detail + ' ' +
        (next.hint || 'Tap or type /tiktok in chat for controls.') : '');
    }
    badge = next;
  }
  function clear() { helpUntil = until = 0; passive = false; fallback = undefined; display(null); }
  function cameraOnly() {
    // The signed camera can still see public outputs during a station
    // reconnect. Never keep an expired viewer count on screen.
    const names = camera() || [];
    const key = names.join(',');
    if (fallback === key) return;
    until = helpUntil = 0;
    fallback = key;
    passive = names.length > 0;
    display(liveBadges(Object.fromEntries(names.map(name => [name, null]))));
  }
  // A passive audience update must never turn a viewer into an operator.
  function audience(studio) {
    if (eligible()) return;
    if (!viewer() || !studio) return clear();
    helpUntil = 0;
    passive = true;
    display(liveBadges(studio));
  }
  function read() {
    if (!eligible()) {
      if (!viewer() || !badge?.channels) clear();
    } else if (now() >= until) cameraOnly();
    else if (badge?.hint && now() >= helpUntil) {
      const { choices, buttons, hint, ...compact } = badge;
      display(compact);
    }
    return badge;
  }
  function receive({ phase, chat, gpu, quality, studio }) {
    if (!eligible()) return clear();
    if (phase === 'offline') {
      if (helpUntil <= now() || passive) cameraOnly();
      return;
    }
    until = now() + 5000;
    fallback = undefined;
    passive = !!studio;
    if (passive) {
      helpUntil = 0;
      return display(liveBadges(studio));
    }
    display(tiktokBadge(phase, chat, gpu, quality));
  }
  function command(text) {
    if (!/^\/tiktok(?:\s|$)/i.test(text)) return false;
    if (!eligible()) return true;
    const action = text.slice(7).trim().toLowerCase();
    helpUntil = 0;
    if (action === 'center') openCenter();
    else if (passive) return true;
    else if (action === 'off' || action === 'on') send({ type: 'tv-control', enabled: action === 'on' });
    else {
      helpUntil = now() + 9000;
      if (!badge) { until = helpUntil; fallback = undefined; }
      display(badge ?? tiktokBadge('offline'));
    }
    return true;
  }
  function tap(choice) {
    const current = read();
    if (!current) return;
    if (choice === 'menu') {
      if (current.choices) { helpUntil = 0; read(); }
      else command('/tiktok');
    } else if (choice === 'cancel' && current.cancel) command('/tiktok off');
    else if (choice === 'open' && current.center) command('/tiktok center');
    else if (current.choices?.includes(choice)) command('/tiktok ' + choice);
  }
  return { read, receive, audience, command, clear, tap };
}
