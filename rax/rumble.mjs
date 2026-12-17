import { padBrowser, playerPads, splitActive } from './pair-desk.mjs';
// 🫨 Rumble: what the room does to your body is felt in the controller's motors.
//
// In the AC Mac app the page asks the app (webkit.messageHandlers.acRumble, the app's
// Rumble class), which drives the Ultimate 2 Wireless Bluetooth handles over HID
// or plays through GameController's haptics: the two handles and,
// where the controller has them, the trigger motors. WebKit's gamepads have no motors
// on macOS, and no page reaches the triggers. Everywhere else (Chrome on the FF1 or a
// Mac) a pad's own vibrationActuator plays it: 'trigger-rumble' where the browser
// offers it, else 'dual-rumble'. A pad with neither is left alone.
//
// strong: the left handle's heavy motor · weak: the right handle's light one ·
// left, right: the trigger motors · ms: how long. Each 0–1.

const bridge = () => { try { return window.webkit?.messageHandlers?.acRumble || null; } catch { return null; } };

let quietUntil = 0; // A kick held back while a longer one is still going.
let off = false;

export function rumble({ strong = 0, weak = 0, left = 0, right = 0, ms = 120 } = {}, { over = false } = {}) {
  if (off) return false;
  const now = performance.now();
  if (!over && now < quietUntil) return false;
  quietUntil = over ? now + ms * 0.6 : quietUntil;
  const native = !splitActive() && bridge();
  if (native) { native.postMessage({ strong, weak, left, right, ms }); return true; }
  let any = false;
  let pads;
  try { pads = playerPads(padBrowser()?.getGamepads?.() || []); }
  catch (error) { if (error.name === 'SecurityError') return false; throw error; }
  for (const pad of pads) {
    const motor = pad?.vibrationActuator;
    if (!motor?.playEffect) continue;
    const effects = motor.effects || [motor.type];
    const trigger = (left || right) && effects.includes('trigger-rumble');
    const handles = () => motor.playEffect('dual-rumble', { duration: ms,
      strongMagnitude: Math.max(strong, left * 0.5), weakMagnitude: Math.max(weak, right * 0.5) });
    const pulse = trigger ? motor.playEffect('trigger-rumble', { duration: ms,
      strongMagnitude: strong, weakMagnitude: weak, leftTrigger: left, rightTrigger: right }).catch(handles) : handles();
    pulse.catch(() => {});
    any = true;
  }
  return any;
}

// The room's kicks, by what happened. Your own shot is in the right trigger; a hit
// on you is in the handles, on the side it came from; a death is long and heavy.
export const kick = {
  shot(auto) { return rumble(auto ? { right: 0.55, strong: 0.22, weak: 0.48, ms: 45 } : { right: 1, strong: 0.38, weak: 0.85, ms: 85 }); },
  zoom() { return rumble({ left: 0.5, weak: 0.32, ms: 40 }); },
  jump() { return rumble({ strong: 0.55, weak: 0.18, ms: 95 }); },
  pad(strength,impact) {
    // The centre pushes the heavy motor. The rim rattles the light one.
    const weight = .34 + .66 * impact;
    return rumble({ strong: .54 * strength * weight, weak: (.66 - .38 * strength) * weight,
      ms: Math.round(30 + 43 * weight) });
  },
  speed() { return rumble({ strong: 0.22, weak: 0.5, ms: 145 }); },
  hit(side = 0) { return rumble({ strong: side > 0 ? 0.35 : 0.8, weak: side < 0 ? 0.35 : 0.8, ms: 160 }, { over: true }); },
  death() { return rumble({ strong: 1, weak: 0.7, left: 0.6, right: 0.6, ms: 650 }, { over: true }); },
  frag() { return rumble({ weak: 0.5, ms: 70 }); },
  // A headshot you made: two sharp taps in the handles, so it is not taken for your own shot in the trigger.
  headshot() {
    const done = rumble({ strong: 0.5, weak: 1, ms: 55 }, { over: true });
    setTimeout(() => rumble({ strong: 0.5, weak: 1, ms: 55 }, { over: true }), 110);
    return done;
  },
  blast(near = 1) { return near > 0.05 ? rumble({ strong: 0.9 * near, weak: 0.5 * near, ms: 260 }) : false; },
};

export function setRumble(on) { off = !on; }
export const rumbling = () => !off;
