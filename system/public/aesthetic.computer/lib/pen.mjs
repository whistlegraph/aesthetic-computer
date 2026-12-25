// ✍️ Pen

// Multi-Touch Story
// Use a concept of 'primary' through nth-pointers.
// The 'primary' behavior is already defined below.
// And now `nth-pointers` can be tacked on.

// TODO
// - [-] Add mouse support for handling multiple mouse button presses:
//      See also: https://github.com/testing-library/user-event/issues/803p
// - [] Add game controller / axis support.

import { Point } from "./geo.mjs";

const { assign, keys } = Object;
const { round } = Math;

const debug = Boolean(window.acDEBUG);

class Pointer {
  x;
  y;
  px;
  py;
  delta;
  #dpx;
  #dpy;
  pressure;
  device;
  pointerId;
  pointerIndex;
  pointerNumber;
  isPrimary;
  button;
  untransformedPosition;
  drawing = false;
  penDragStartPos;
  dragBox;
  lastMoveTime = performance.now(); // Track last movement for idle detection
  // These are only used to calculate the liminal event delta.

  // Helpers for computing delta.
  saveDelta() {
    this.delta = {
      x: this.x - this.#dpx,
      y: this.y - this.#dpy,
    };
  }

  saveDeltaP() {
    this.#dpx = this.x;
    this.#dpy = this.y;
  }
}

export class Pen {
  // Global data for the overall pen system.
  point; // + Used globally (transform to screen space fn)
  changedInPiece = false; // + Used globally.
  events = []; // + Used globally to hold all events.

  #lastP; // + Used globally, in the renderer.
  cursorCode; // + Used globally, in the renderer.
  penCursor = false; // + Used globally, in the renderer.

  pointers = {}; // Stores an object of `Pointers` to keep track of each gesture.

  pointerCount = 0;

  // `point` is a transform function for projecting coordinates from screen
  // space to virtual screen space.
  constructor(point, contactChanged, cancelCapturedDrag) {
    this.point = point;

    // Add pointer events.
    const pen = this;

    // Prevent double-tap delay and cancel double-click in certain modes.
    // Reference: StackOverflow Q/A — "Prevent double-tap delay" (answer):
    // https://stackoverflow.com/a/71025095
    // Rationale:
    // - Using an expression like "touchend" || "dblclick" evaluates to "touchend"
    //   so the other event isn't registered. We register both explicitly.
    // - We pass { passive: false } so that calling event.preventDefault() on
    //   touch events actually takes effect in browsers that default to passive.
    // - The goal is to prevent double-tap-to-zoom when `native-cursor` is not set.
    const preventDoubleTap = (event) => {
      if (event.type === "touchend" && this.keepTap?.()) return; // Its click opens the keyboard.
      // Only prevent double tap to Zoom if native-cursor is disabled.
      if (document.body.classList.contains("native-cursor") === false) {
        event.preventDefault();
        event.stopImmediatePropagation();
      }
    };
    window.addEventListener("touchend", preventDoubleTap, { passive: false });
    window.addEventListener("dblclick", preventDoubleTap, { passive: false });

    // Prevent context click.
    window.addEventListener("contextmenu", function (e) {
      if (e.target.tagName !== "IMG") e.preventDefault();
    });

    // Mouse only...
    window.addEventListener("mousedown", (e) => {
      const pointer = pen.pointers[1];
      if (!pointer) return;

      if (pointer.button !== e.button) {
        if (!pointer.buttons.includes(e.button)) pointer.buttons.push(e.button);
        const newPointer = { ...pointer };
        newPointer.button = e.button;
        pen.#event("touch", newPointer);
      }
    });

    window.addEventListener("mouseup", (e) => {
      const pointer = pen.pointers[1];
      if (!pointer) return;

      const buttonIndex = pointer.buttons.indexOf(e.button);
      if (buttonIndex > -1) pointer.buttons.splice(buttonIndex, 1);

      if (pointer.button !== e.button) {
        const newPointer = { ...pointer };
        newPointer.button = e.button;
        pen.#event("lift", newPointer);
      }
    });

    let captured;
    function cancelDrag() {
      if (!captured) return;
      const {id, target, pointerId} = captured;
      captured = undefined;
      const pointer = pen.pointers[id];
      if (pointer) {
        pointer.drawing = false;
        pointer.dragBox = undefined;
      }
      if (target.hasPointerCapture(pointerId)) target.releasePointerCapture(pointerId);
      cancelCapturedDrag.cancel(id);
      contactChanged?.();
    }

    // ***Touch***
    function getPointerId(e) {
      return e.pointerType === "pen" || e.isPrimary ? 1 : e.pointerId;
    }

    window.addEventListener("pointerdown", (e) => {
      const pointerId = getPointerId(e);

      // Make sure the pointer we are using is already being tracked.
      // Always make a new pointer on pointerdown. 23.10.03.19.39
      let pointer = pen.pointers[pointerId];

      // If it doesn't exist, then make a new pointer and push to pointers.
      if (!pointer) {
        // Create a new `Pointer` to track an individual gesture.
        pointer = new Pointer();

        // Assign data to individual pointer.
        assign(pointer, point(e.x, e.y));
        pointer.px = pointer.x;
        pointer.py = pointer.y;
        pointer.saveDeltaP();

        pointer.untransformedPosition = { x: e.x, y: e.y };
        pointer.pressure = reportPressure(e);
        pointer.drawing = true;
        pointer.button = e.button; // Should this be deprecated? 22.11.07.22.13
        pointer.buttons = [e.button];

        pointer.penDragStartPos = { x: pointer.x, y: pointer.y };

        pointer.device = e.pointerType;

        pointer.pointerId = pointerId;

        pointer.isPrimary = e.isPrimary;
        pointer.pointerNumber = this.pointerCount;
        this.pointerCount += 1;

        pen.pointers[pointerId] = pointer;
        pointer.pointerIndex = keys(pen.pointers).length - 1;
      } else {
        assign(pointer, point(e.x, e.y));
        pointer.px = pointer.x;
        pointer.py = pointer.y;
        pointer.saveDeltaP();

        pointer.untransformedPosition = { x: e.x, y: e.y };
        pointer.pressure = reportPressure(e);

        pointer.drawing = true;

        pointer.button = e.button; // Should this be deprecated? 22.11.07.22.13
        pointer.buttons = [e.button];

        pointer.penDragStartPos = { x: pointer.x, y: pointer.y };

        pointer.device = e.pointerType;
      }

      pointer.dragBox = {
        x: pointer.penDragStartPos.x,
        y: pointer.penDragStartPos.y,
        w: 1,
        h: 1,
      };

      // Set `pen` globals.
      pen.penCursor = true;
      if (e.pointerType !== "mouse") pen.penCursor = false;
      pointer.inputStamp = e.timeStamp;
      if (cancelCapturedDrag?.enabled() && e.isPrimary && e.button === 0 && e.target?.id === "aesthetic-computer") {
        captured = {id:pointerId, pointerId:e.pointerId, target:e.target};
        try { e.target.setPointerCapture(e.pointerId); } catch { /* detached or synthetic pointer */ }
      }
      // A Shift press and the start of a pan can share a frame. The worker
      // receives pointer events before keyboard events in that frame.
      pen.#event("touch", pointer, { shift: e.shiftKey });
      contactChanged?.();
      // console.log(pointer.drawing, pointer.device, e.device, pen.penCursor);
    });

    // ***Move (Hover) and Draw (Drag)***
    window.addEventListener("pointermove", (e) => {
      if (captured?.pointerId === e.pointerId && e.pointerType === "mouse" && !(e.buttons & 1)) cancelDrag();
      const pointerId = getPointerId(e);
      // Make sure the pointer we are using is already being tracked.
      let pointer = pen.pointers[pointerId];

      // If it doesn't exist, then make a new pointer and push to pointers.
      if (!pointer) {
        pointer = new Pointer();
        assign(pointer, point(e.x, e.y));
        pointer.px = pointer.x;
        pointer.py = pointer.y;
        pointer.saveDeltaP();
        pointer.untransformedPosition = { x: e.x, y: e.y };
        pointer.pressure = reportPressure(e);
        pointer.button = e.button; // Should this be deprecated? 22.11.07.22.13
        pointer.buttons = [e.button];
        // pointer.buttons = [e.button];
        pointer.device = e.pointerType;
        pointer.pointerId = pointerId;
        pointer.isPrimary = e.isPrimary;
        pointer.pointerNumber = this.pointerCount;
        this.pointerCount += 1;
        pen.pointers[pointerId] = pointer;
        pointer.pointerIndex = keys(pen.pointers).length - 1;
      }

      assign(pointer, point(e.x, e.y));

      pointer.untransformedPosition = { x: e.x, y: e.y };
      pointer.pressure = reportPressure(e);
      pointer.inputInterval = (e.timeStamp - pointer.inputStamp) / 1000;
      pointer.inputStamp = e.timeStamp;
      pointer.lastMoveTime = performance.now(); // Update last movement time

      // Check if pointer is close to window edges (within 50px)
      const edgeThreshold = 50;
      const windowWidth = window.innerWidth;
      const windowHeight = window.innerHeight;
      const x = e.x;
      const y = e.y;
      
      if (x < edgeThreshold || x > windowWidth - edgeThreshold || 
          y < edgeThreshold || y > windowHeight - edgeThreshold) {
        // console.log(`📍 Pointer near edge: x=${x}, y=${y}, window=${windowWidth}x${windowHeight}`);
      }

      pointer.saveDelta();

      if (pointer.drawing) {
        const penDragAmount = {
          x: pointer.x - pointer.penDragStartPos.x,
          y: pointer.y - pointer.penDragStartPos.y,
        };

        pointer.dragBox = {
          x: pointer.penDragStartPos.x,
          y: pointer.penDragStartPos.y,
          w: penDragAmount.x,
          h: penDragAmount.y,
        };
        // Only send an event if the new point differs from the last.
        pointerMoveEvent("draw", pointer);
      } else {
        // Set the delta to the movement, which will work when
        // pointer locked.
        // TODO: Make sure movementX here relates to the resolution.
        if (document.pointerLockElement)
          pointer.delta = { x: e.movementX / 2, y: e.movementY / 2 };
        pointerMoveEvent("move", pointer);
      }

      pointer.saveDeltaP();

      // TODO: This could be renamed? 22.09.30.10.56
      pen.changedInPiece = true; //delta.x !== 0 || delta.y !== 0;

      // Set `pen` globals.
      pen.penCursor = true;
      if (e.pointerType !== "mouse") pen.penCursor = false;
      // console.log("type:", e.pointerType, "cursor:", pen.penCursor);
    });

    function pointerMoveEvent(type, pointer) {
      // px/py stay fixed for a display frame. A stroke can return to that
      // pixel before the next frame, so compare successive input samples.
      const changed = type === "draw"
        ? pointer.delta.x !== 0 || pointer.delta.y !== 0 ||
          pointer.preciseX !== undefined || pointer.device === "pen"
        : !Point.equals(pointer, { x: pointer.px, y: pointer.py });
      if (changed || document.pointerLockElement) pen.#event(type, pointer);
    }

    // window.addEventListener("touchstart", (e) => {
    //   console.log("🟢 Touch start!", e, navigator.maxTouchPoints);
    // });

    // window.addEventListener("touchend", (e) => {
    //   console.log("🔴 Touch end!", e);
    // });

    // ***Lift***
    function up(e) {
      if (captured?.pointerId === e.pointerId) {
        if (e.type === "pointercancel" || e.clientX < 0 || e.clientY < 0 ||
            e.clientX >= window.innerWidth || e.clientY >= window.innerHeight) {
          cancelDrag();
          return;
        }
        captured = undefined; // Browsers release capture automatically on up.
      }
      const pointerId = getPointerId(e);
      const pointer = pen.pointers[pointerId];
      if (!pointer) return;
      if (pointer.drawing) {
        // 👆 A finished gesture may be a directional swipe. Emit `swipe:<dir>`
        // *before* `lift` so pieces can move on the swipe and suppress the tap.
        // A fast tap or pen lift can travel beyond the final pointermove.
        // A cancellation may report (0, 0), so keep its last known point.
        if (e.type === "pointerup" && !document.pointerLockElement &&
            Number.isFinite(e.x) && Number.isFinite(e.y)) {
          const end = point(e.x, e.y);
          if (!Point.equals(pointer, end)) {
            assign(pointer, end);
            pointer.untransformedPosition = { x: e.x, y: e.y };
            pointer.saveDelta();
            pointer.saveDeltaP();
            const start = pointer.penDragStartPos;
            if (start) pointer.dragBox = { ...start, w: pointer.x - start.x, h: pointer.y - start.y };
          }
        }
        pen.#detectSwipe(pointer);
        pen.#event("lift", pointer);
      }
      pointer.drawing = false;
      pointer.dragBox = undefined;
      pen.penCursor = true;
      if (e.pointerType !== "mouse") pen.penCursor = false;
      // Delete pointer only if we are using touch.
      if (e.pointerType === "touch" || e.pointerType === "pen") {
        delete pen.pointers[pointerId];
        if (keys(pen.pointers).length === 0) pen.pointerCount = 0;
      }
      contactChanged?.();
    }

    window.addEventListener("pointerup", up);
    window.addEventListener("pointercancel", up);
    if (cancelCapturedDrag) {
      window.addEventListener("lostpointercapture", e => { if (captured?.pointerId === e.pointerId) cancelDrag(); });
      window.addEventListener("blur", cancelDrag);
      document.addEventListener("visibilitychange", () => { if (document.hidden) cancelDrag(); });
    }

    // Automatically dispatch a pointer release when hidden.
    document.addEventListener("visibilitychange", function () {
      if (document.hidden) pen.up();
    });

    // Handle pointer leaving the window - send message to cancel UI interactions
    window.addEventListener("pointerleave", function (e) {
      // Send message to worker to cancel any active UI button interactions
      if (window.acSEND) {
        window.acSEND({ 
          type: "ui:cancel-interactions", 
          content: { 
            x: e.x, 
            y: e.y, 
            pointer: e.pointerId,
            reason: "pointerleave"
          } 
        });
      }
    });
    
    window.addEventListener("mouseleave", function (e) {
      // Send message to worker to cancel any active UI button interactions
      if (window.acSEND) {
        window.acSEND({ 
          type: "ui:cancel-interactions", 
          content: { 
            x: e.x, 
            y: e.y, 
            pointer: e.pointerId,
            reason: "mouseleave"
          } 
        });
      }
    });

    document.addEventListener("pointerleave", function (e) {
      // Send UI cancellation message
      if (window.acSEND) {
        window.acSEND({ 
          type: "ui:cancel-interactions", 
          content: { 
            x: e.x, 
            y: e.y, 
            pointer: e.pointerId,
            reason: "document-pointerleave"
          } 
        });
      }
    });

    document.body.addEventListener("pointerleave", function (e) {
      // Send UI cancellation message
      if (window.acSEND) {
        window.acSEND({ 
          type: "ui:cancel-interactions", 
          content: { 
            x: e.x, 
            y: e.y, 
            pointer: e.pointerId,
            reason: "body-pointerleave"
          } 
        });
      }
    });

    // Mousewheel
    // https://developer.mozilla.org/en-US/docs/Web/API/Element/wheel_event
    window.addEventListener("wheel", (e) => {
      // Get the wheel direction... probably from the mouse.
      const dir = Math.sign(e.deltaY);
      pen.events.push({ name: "wheel", dir, device: "n/a", isPrimary: true });
    });

    // Pressure Detection
    let forceTouchPressure = 0;
    let forceTouchEnabled = false;

    // MacBook Trackpad Pressure (in Safari)
    // TODO: When shipping natively for macOS:
    //       - Report or re-report actual pen events for:
    //         https://developer.mozilla.org/en-US/docs/Web/API/Force_Touch_events
    // When webkitForce > 2 the button is held down quickly,
    // so we don't report anything. (It's a separate gesture)
    // Otherwise, normalize the pressure from 0-1.
    // Note: e.webkitForce reports from 1-3 by default.
    window.addEventListener("webkitmouseforcechanged", (e) => {
      forceTouchEnabled = true;
      if (e.webkitForce >= 2) {
        forceTouchPressure = 0;
      } else {
        forceTouchPressure = Math.max(0, e.webkitForce - 1);
      }
    });

    function reportPressure(e) {

      // TODO: Re-enable pressure.
      let pressure;
      // If the device is a trackpad (probably on a MacBook and in Safari)
      if (forceTouchEnabled) {
        pressure = forceTouchPressure;
      } else {
        // If pressure sensitivity doesn't exist then force it to be 1.
        pressure = e.pressure || 1;

        // Unless the device type is a pen, then make it 0. This assumes all pens
        // have pressure sensitivity.
        if (pen.device === "pen" && pressure === 1) {
          pressure = 0;
        }
        // If the device is a mouse, then set it to 1.
        if (pen.device === "mouse") pressure = 1;
      }
      return pressure;

      // return 1;
    }

    return pen;
  }

  // Synthesize a pointer up event.
  up() {
    window.dispatchEvent(
      new PointerEvent("pointerup", {
        bubbles: true,
        cancelable: true,
        view: window,
        pointerId: 1, // First "finger" or mouse.
        button: 0, // Left button.
      }),
    );
  }

  // TODO: Fix pointer delta issues.
  updatePastPositions() {
    for (const pointer in this.pointers) {
      const p = this.pointers[pointer];
      p.px = p.x;
      p.py = p.y;
      p.delta = { x: 0, y: 0 };
    }
  }

  retransformPosition() {
    assign(
      this,
      this.point(this.untransformedPosition?.x, this.untransformedPosition?.y),
    );
  }

  normalizedPosition(rect) {
    if (this.untransformedPosition) {
      return {
        x: (this.untransformedPosition.x - rect.x) / rect.width,
        y: (this.untransformedPosition.y - rect.y) / rect.height,
      };
    } else {
      return { x: undefined, y: undefined };
    }
  }

  // 👆 Classify a finished gesture as a directional swipe (left/right/up/down)
  // and emit a `swipe:<direction>` pen event. The whole-gesture travel must
  // clear `SWIPE_MIN` virtual pixels on its dominant axis; shorter gestures stay
  // taps. Fired just before `lift` (see `up`) so pieces see the swipe first.
  #detectSwipe(pointer) {
    const start = pointer.penDragStartPos;
    if (!start) return;
    const dx = pointer.x - start.x;
    const dy = pointer.y - start.y;
    const adx = Math.abs(dx);
    const ady = Math.abs(dy);
    const SWIPE_MIN = 24; // virtual pixels of travel needed to count as a swipe
    if (Math.max(adx, ady) < SWIPE_MIN) return; // too short → it was a tap
    const direction =
      adx >= ady ? (dx < 0 ? "left" : "right") : dy < 0 ? "up" : "down";
    this.#event("swipe", pointer, { direction });
  }

  // TODO: Merge this logic into the above events & consolidate class properties.
  // Check the hardware for any changes.
  #event(name, pointer, extra = {}) {
    const pen = this;

    // 💁 Calculate pointer delta based on the pointer's lastEvent so it
    //    can be cleared for each subsequent event.

    //    This is different from px and py, which do not reset and keep
    //    track of the last position.

    pen.events.push({
      name,
      device: pointer.device,
      id: pointer.pointerId,
      isPrimary: pointer.isPrimary,
      index: pointer.pointerIndex + 1, // 0 based index of pointers.
      pointer: pointer.pointerNumber + 1, // 1 based index of pointers.
      button: pointer.button,
      buttons: pointer.buttons,
      x: pointer.x,
      y: pointer.y,
      px: pointer.px,
      py: pointer.py,
      delta: pointer.delta,
      pressure: pointer.pressure,
      drag: pointer.dragBox,
      ...(pointer.preciseX !== undefined && {preciseX:pointer.preciseX, preciseY:pointer.preciseY, inputInterval:pointer.inputInterval}),
      penChanged: this.changedInPiece,
      ...extra, // e.g. { direction } for swipe events
    });

    // Assign data to individual pointer.
  }

  render(ctx, bouRect) {
    const s = 14, r = bouRect;
    if (this.#lastP) {
      ctx.clearRect(this.#lastP.x - r.x - s, this.#lastP.y - r.y - s, s * 2.5, s * 2.5);
    }
    const pointer = this.pointers[1];
    if (!this.penCursor || !pointer || document.documentElement.classList.contains("prompt-pointer-hidden")) {
      this.#lastP = null;
      return;
    }
    const p = pointer.untransformedPosition;
    if (this.#lastP) assign(this.#lastP, p);
    else this.#lastP = { x: p.x, y: p.y };

    // Remove native cursor if it was turned off.
    if (this.cursorCode != "native") {
      if (document.body.classList.contains("native-cursor")) {
        document.body.classList.remove("native-cursor");
        // Drop any stale inline cursor from a previous "native" set —
        // inline style beats the stylesheet, so leaving `auto` here pins
        // the OS arrow and hides the CSS SVG cursor for good.
        document.body.style.cursor = "";
      }
    }

    if (!this.cursorCode || this.cursorCode === "precise") {
      /*
      // 🎯 Precise
      ctx.lineCap = "round";

      const radius = 2;
      const gap = 7.5,
        to = 10;

      // Offset for the shadow graphics
      const offsetX = 2;
      const offsetY = 2;

      // Draw shadow graphics first
      ctx.save();
      ctx.translate(round(p.x - r.x) + offsetX, round(p.y - r.y) + offsetY);

      // A. Draw the shadow circle in the center.
      ctx.beginPath();
      ctx.arc(0, 0, radius, 0, 2 * Math.PI);
      ctx.fillStyle = "rgba(0, 0, 0, 0.5)"; // Half-opacity black
      ctx.fill();

      // Drawing the shadow cross
      ctx.beginPath();
      ctx.moveTo(0, -gap);
      ctx.lineTo(0, -to);
      ctx.moveTo(0, gap);
      ctx.lineTo(0, to);
      ctx.moveTo(-gap, 0);
      ctx.lineTo(-to, 0);
      ctx.moveTo(gap, 0);
      ctx.lineTo(to, 0);

      ctx.strokeStyle = "rgba(0, 0, 0, 0.5)"; // Half-opacity black
      ctx.lineWidth = 4;
      ctx.stroke();
      ctx.restore();

      // Now, you can proceed to draw your main graphics as you've shown before

      ctx.save();
      ctx.translate(round(p.x - r.x), round(p.y - r.y));

      // A. Make circle in center.
      ctx.beginPath();
      ctx.arc(0, 0, radius, 0, 2 * Math.PI);

      ctx.fillStyle = "white";
      ctx.fill();

      ctx.beginPath();
      ctx.moveTo(0, -gap); // Over
      ctx.lineTo(0, -to);
      ctx.moveTo(0, gap); // Under
      ctx.lineTo(0, to);
      ctx.moveTo(-gap, 0); // Left
      ctx.lineTo(-to, 0);
      ctx.moveTo(gap, 0); // Right
      ctx.lineTo(to, 0);

      ctx.strokeStyle = "rgb(0, 255, 255)";
      ctx.lineWidth = 4;
      ctx.stroke();
      ctx.restore();
      */
    } else if (this.cursorCode === "tiny") {
      // 🦐 Tiny
      const g = 3;
      const l = g + 1;
      ctx.lineCap = "square";

      ctx.save();
      ctx.translate(round(p.x - r.x), round(p.y - r.y));

      ctx.beginPath();
      ctx.moveTo(0, -g); // Over
      ctx.lineTo(0, -l);
      ctx.moveTo(0, g); // Under
      ctx.lineTo(0, l);
      ctx.moveTo(-g, 0); // Left
      ctx.lineTo(-l, 0);
      ctx.moveTo(g, 0); // Right
      ctx.lineTo(l, 0);

      ctx.strokeStyle = "rgba(255, 255, 0, 0.75)";
      ctx.lineWidth = 3;
      ctx.stroke();

      ctx.restore();
    } else if (this.cursorCode === "dot") {
      ctx.lineCap = "round";
      ctx.save();
      ctx.translate(round(p.x - r.x), round(p.y - r.y));
      ctx.beginPath();
      ctx.lineTo(0, 0); // bottom right

      ctx.strokeStyle = "rgba(255, 255, 255, 0.9)";
      ctx.lineWidth = 5;
      ctx.stroke();
      ctx.restore();
    } else if (this.cursorCode === "none") {
      // ...
    } else if (this.cursorCode === "native") {
      if (document.body.classList.contains("native-cursor") === false) {
        document.body.classList.add("native-cursor");
      }
    }
  }

  setCursorCode(code) {
    this.cursorCode = code;
  }
}
