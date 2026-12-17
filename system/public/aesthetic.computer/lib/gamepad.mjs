export const BUTTON = { A: 0, B: 1, X: 2, Y: 3, LB: 4, RB: 5, LT: 6, RT: 7, VIEW: 8, START: 9, L3: 10, R3: 11, DUP: 12, DDOWN: 13, DLEFT: 14, DRIGHT: 15, HOME: 16 };

// The FF1 sees the wired 8BitDo Ultimate 2 as a standard pad with four axes.
export const ULTIMATE_2_USB = /\b2dc8(?:\s+product:\s*|[-:])310b\b/i;

// 🎮 An 8BitDo Ultimate 2 over Bluetooth on Linux (the FF1) has no standard
// mapping. Linux can also report this device with zero vendor and product IDs.
// Both report 24 raw buttons and 8 axes, its triggers and d-pad among the axes.
// AC and Rax use SDL_GameControllerDB layout 05000000c82d00001260000001000000.
// A trigger reports zero until touched. Until then it is at rest.
export const ULTIMATE_2 = /8bitdo ultimate 2 wireless.*vendor: (?:2dc8 product: 6012|0000 product: 0000)\b/i;
const triggersMoved = new Map();
globalThis.addEventListener?.("gamepaddisconnected", ({ gamepad }) => triggersMoved.delete(gamepad.index));

export function toStandard(pad) {
  if (!pad || pad.mapping !== "" || !ULTIMATE_2.test(pad.id) || pad.buttons.length !== 24 || pad.axes.length !== 8) return pad;
  const { axes, buttons: b } = pad;
  const button = (value) => ({ value, pressed: value > 0.5, touched: value > 0 });
  const moved = triggersMoved.get(pad.index) || [false, false];
  for (const [i, at] of [[0, 5], [1, 4]]) if (axes[at] !== 0) moved[i] = true;
  triggersMoved.set(pad.index, moved);
  const trigger = (axis, i) => button(moved[i] ? (axis + 1) / 2 : 0);
  const buttons = [
    b[0], b[1], b[3], b[4], b[6], b[7],
    trigger(axes[5], 0), trigger(axes[4], 1),
    b[10], b[11], b[13], b[14],
    button(Number(axes[7] < -0.5)), button(Number(axes[7] > 0.5)),
    button(Number(axes[6] < -0.5)), button(Number(axes[6] > 0.5)), b[12],
  ];
  return { id: pad.id, index: pad.index, connected: pad.connected, mapping: "standard", timestamp: pad.timestamp, axes: axes.slice(0, 4), buttons };
}

// Chromium can leave keyboard focus in the FF1 playlist while its visible artwork owns the pad.
export function padHasFocus() {
  return !document.hidden && (document.hasFocus() ||
    Array.from(location.ancestorOrigins || []).includes("http://127.0.0.1:8080"));
}

// Preserve browser slots for callers that address a controller by index.
export function readGamepads(browser = globalThis.navigator) {
  try {
    return Array.from(browser?.getGamepads?.() ?? [], toStandard);
  } catch (error) {
    if (error.name === "SecurityError") return [];
    throw error;
  }
}

export function connectedPads() {
  try { return readGamepads().filter(p => p?.connected); }
  catch { return []; }
}

export class Gamepad {
  events = [];           // All events (backwards compatible)
  eventsByGamepad = [];  // Events separated by gamepad index
  deviceData = [];

  constructor() {
    // Poll only while a pad is connected: the 8 ms timer used to run in every
    // window from boot, controller or not, and kept each one awake
    // (2026-11-08). A pad shows up with `gamepadconnected`, which the browser
    // sends after its first press.
    let timer = 0;
    const startPolling = () => {
      if (!timer) timer = setInterval(poll, 8);
    };
    const stopPollingIfNone = () => {
      if (timer && !connectedPads().length) {
        clearInterval(timer);
        timer = 0;
      }
    };

    window.addEventListener("gamepadconnected", (event) => {
      // console.log("🎮 Gamepad connected:", event.gamepad);
      delete this.deviceData[event.gamepad.index];
      startPolling();
    });

    window.addEventListener("gamepaddisconnected", (event) => {
      // console.log("🎮 Gamepad disconnected:", event.gamepad);
      delete this.deviceData[event.gamepad.index];
      stopPollingIfNone();
    });

    const poll = () => {
      connectedPads().forEach((gamepad) => {
        const gi = gamepad.index;

        gamepad.buttons.forEach((button, bi) => {
          const prevButton = this.deviceData[gi]?.buttons[bi] || {
            pressed: false,
          };
          if (button.pressed !== prevButton.pressed) {
            const action = button.pressed ? "push" : "release";
            const name = `gamepad:${gi}:button:${bi}:${action}`;
            const event = { 
              name, 
              createdAt: Date.now(),
              gamepad: gi, 
              button: bi, 
              action,
              gamepadId: gamepad.id // Include gamepad name/type
            };
            this.events.push(event);
            // Also add to per-gamepad array
            if (!this.eventsByGamepad[gi]) this.eventsByGamepad[gi] = [];
            this.eventsByGamepad[gi].push(event);
          }
        });

        const deadzone = 0.15;
        const changeThreshold = 0.05; // Increased threshold for more aggressive filtering

        gamepad.axes.forEach((value, ai) => {
          // Filter out broken axes on specific controllers
          // 8BitDo Micro (2dc8:9020) only has axes 0-1 for D-pad, axes 2+ are false positives
          const is8BitDo = gamepad.id && gamepad.id.includes("2dc8") && gamepad.id.includes("9020");
          if (is8BitDo && ai > 1) return; // Skip axes 2+ on 8BitDo Micro
          
          // Clamp axis values to valid range [-1, 1]
          value = Math.max(-1, Math.min(1, value));
          
          const prevValue = this.deviceData[gi]?.axes[ai] || 0;
          
          // Skip if value hasn't changed enough (stuck/broken/drifting axis)
          if (Math.abs(value - prevValue) < changeThreshold) return;
          
          // Apply deadzone - only create event if axis is outside deadzone
          if (Math.abs(value) > deadzone) {
            const name = `gamepad:${gi}:axis:${ai}:move`;
            const event = { 
              name, 
              createdAt: Date.now(),
              gamepad: gi, 
              axis: ai, 
              value,
              gamepadId: gamepad.id // Include gamepad name/type
            };
            this.events.push(event);
            // Also add to per-gamepad array
            if (!this.eventsByGamepad[gi]) this.eventsByGamepad[gi] = [];
            this.eventsByGamepad[gi].push(event);
          } else if (Math.abs(prevValue) > deadzone) {
            // Send a zero event when returning to deadzone from active state
            const name = `gamepad:${gi}:axis:${ai}:move`;
            const event = { 
              name, 
              createdAt: Date.now(),
              gamepad: gi, 
              axis: ai, 
              value: 0,
              gamepadId: gamepad.id
            };
            this.events.push(event);
            if (!this.eventsByGamepad[gi]) this.eventsByGamepad[gi] = [];
            this.eventsByGamepad[gi].push(event);
          }
        });

        this.deviceData[gi] = {
          buttons: gamepad.buttons.map((button) => ({
            pressed: button.pressed,
          })),
          axes: [...gamepad.axes],
          id: gamepad.id, // Store the gamepad ID
        };
      });
    }; // Polled every 8 ms (~120 FPS) while a pad is connected.

    if (connectedPads().length) startPolling();
  }

  // Clear all events (both unified and per-gamepad arrays)
  clearEvents() {
    this.events.length = 0;
    this.eventsByGamepad.forEach(arr => arr && (arr.length = 0));
  }
}
