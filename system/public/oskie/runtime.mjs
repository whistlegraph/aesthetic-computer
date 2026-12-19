// Both functions are serialized into an opaque-origin iframe. User modules
// execute only in its dedicated worker, never in the signed-in AC window.
export function gameWorker() {
  // The standalone player owns its timer. An embedded player supplies one
  // MessagePort and the number of fixed simulation steps for each picture.
  let panel;
  const sounds = [];
  let canvas,
    ctx,
    bitmap,
    game,
    mod,
    view = { width: 1920, height: 1080 },
    pointer = { x: 0, y: 0, down: false, active: false },
    pendingPress,
    keys = [],
    pads = [],
    time = 0,
    running = false,
    api;
  const urls = new Map(),
    pending = new Set();
  const color = (r = 255, g = r, b = r) => `rgb(${r},${g},${b})`;
  const fault = (e) => {
    running = false;
    (panel || self).postMessage({
      type: "error",
      error: String(e?.message || e).slice(0, 2000),
    });
  };
  self.addEventListener("unhandledrejection", (e) => {
    e.preventDefault();
    fault(e.reason);
  });
  const fileURL = (path) => {
    if (urls.has(path)) return urls.get(path);
    if (pending.has(path))
      throw Error("Cyclic imports are not supported: " + path);
    const file = game.files[path];
    if (!file) throw Error("Missing bundled file: " + path);
    pending.add(path);
    let body =
      file.text ?? Uint8Array.from(atob(file.base64), (c) => c.charCodeAt(0));
    if (/\.m?js$/.test(path))
      body = body.replace(
        /(\bfrom\s*|\bimport\s*\(?\s*)(["'])(\.\.?\/[^"']+)\2/g,
        (match, lead, quote, spec) => {
          const resolved = new URL(
            spec,
            "https://bundle.invalid/" + path,
          ).pathname.slice(1);
          return lead + quote + fileURL(resolved) + quote;
        },
      );
    const url = URL.createObjectURL(
      new Blob([body], {
        type: /\.m?js$/.test(path) ? "text/javascript" : file.type,
      }),
    );
    pending.delete(path);
    urls.set(path, url);
    return url;
  };
  const call = (name) => {
    if (typeof mod?.[name] === "function") mod[name](api);
  };
  let previous = 0,
    accumulator = 0,
    nextPaint = 0;
  const interval = 1000 / 60;
  // Clock standalone games from the display. Keep the 60 Hz paint budget
  // on faster screens and discard missed deadlines after a pause.
  function refresh(stamp) {
    if (stamp < nextPaint - 1) return self.requestAnimationFrame(refresh);
    nextPaint += interval;
    if (nextPaint <= stamp) nextPaint = stamp + interval;
    frame();
  }
  function frame(steps, alpha) {
    if (!running) return;
    if (!panel) {
      const stamp = performance.now();
      accumulator += Math.min(0.1, (stamp - previous) / 1000);
      previous = stamp;
      steps = Math.floor(accumulator * 60);
      accumulator -= steps / 60;
    }
    try {
      for (let i = 0; i < steps; i++) {
        time += 1 / 60;
        call("sim");
        if (typeof mod?.sim === "function") pendingPress = undefined;
      }
      if (panel && typeof mod?.paint === "function") mod.paint(api, alpha);
      else call("paint");
      if (typeof mod?.sim !== "function") pendingPress = undefined;
      if (panel) {
        const pixels = ctx.getImageData(0, 0, canvas.width, canvas.height).data;
        panel.postMessage({type: "pixels", pixels, sounds: sounds.splice(0)}, [pixels.buffer]);
        return;
      }
    } catch (e) {
      fault(e);
      return;
    }
    if (typeof self.requestAnimationFrame === "function") self.requestAnimationFrame(refresh);
    else setTimeout(frame, Math.max(0, interval - (performance.now() - previous)));
  }
  self.onmessage = async function receive({ data: d, ports }) {
    try {
      if (d.type === "input" || (panel && d.type === "step")) {
        // A quick tap can arrive and end between ticks. Give the next tick
        // the contact position once, even if the pointer has since moved.
        // Embedded panels already capture presses alongside their steps.
        if (!panel) {
          if (d.cancel) pendingPress = undefined;
          else if (d.pointer.down && !pointer.down) pendingPress = d.pointer;
        }
        pointer = d.pointer;
        keys = d.keys;
        pads = panel ? (d.pad ? [d.pad] : []) : d.pads;
        // The room sends one turn at a time. Only the fixed wall can
        // request this mode, never a file opened in a standalone player.
        if (panel && api.sharedDisplay) {
          if (d.shared === undefined || typeof mod?.shared !== "function") throw Error("Missing shared display");
          await mod.shared(d.shared);
        }
        if (panel) frame(d.steps, d.alpha);
        return;
      }
      if (d.type === "size") {
        view = { width: (1080 * d.width) / d.height, height: 1080 };
        canvas.width = Math.min(1920, d.width);
        canvas.height = Math.round((canvas.width * d.height) / d.width);
        ctx.setTransform(
          canvas.width / view.width,
          0,
          0,
          canvas.height / 1080,
          0,
          0,
        );
        return;
      }
      if (d.type === "capture") {
        if (canvas && running) {
          const blob = await canvas.convertToBlob({ type: "image/png" });
          if (blob.size < 650000)
            postMessage({ type: "frame", bytes: await blob.arrayBuffer() });
        }
        return;
      }
      if (d.type !== "start" || canvas) return;
      if (d.panel) {
        panel = ports[0];
        panel.onmessage = receive;
      }
      canvas = panel ? new OffscreenCanvas(d.panel.width, d.panel.height) : d.canvas;
      ctx = canvas.getContext("2d", {willReadFrequently: !!panel});
      game = d.bundle;
      view = { width: (1080 * canvas.width) / canvas.height, height: 1080 };
      ctx.setTransform(
        canvas.width / view.width,
        0,
        0,
        canvas.height / 1080,
        0,
        0,
      );
      api = Object.freeze({
        manifest: game.manifest,
        author: game.manifest.author,
        engine: "ac-game-1",
        sharedDisplay: !!d.panel?.sharedDisplay,
        view: () => ({ ...view }),
        now: () => time,
        pointer: () => ({ ...(pendingPress || pointer) }),
        keys: () => [...keys],
        cursor: (name) => postMessage({ type: "cursor", name: String(name) }),
        pad: (i = 0) =>
          pads[i] || {
            connected: keys.length > 0,
            down: keys.map(
              (k) =>
                ({
                  KeyW: "ArrowUp",
                  KeyA: "ArrowLeft",
                  KeyS: "ArrowDown",
                  KeyD: "ArrowRight",
                  KeyJ: "X",
                  KeyK: "A",
                  Space: "B",
                  Enter: "A",
                })[k] || k,
            ),
            leftX: 0,
            leftY: 0,
            rightX: 0,
            rightY: 0,
          },
        wipe: (r = 0, g = r, b = r) => {
          ctx.fillStyle = color(r, g, b);
          ctx.fillRect(0, 0, view.width, 1080);
        },
        // A cartridge can supply its own depth-tested pixels. Draw in the
        // existing 2D context so the HUD and the room still see one image.
        bitmap: (pixels, cols, rows, x, y, w, h) => {
          if (!(pixels instanceof Uint8ClampedArray) || !Number.isInteger(cols) ||
              !Number.isInteger(rows) || cols <= 0 || rows <= 0 || cols > 2048 ||
              rows > 2048 || pixels.length !== 4 * cols * rows ||
              ![x, y, w, h].every(Number.isFinite)) return;
          const image = new ImageData(pixels, cols, rows);
          if (cols === canvas.width && rows === canvas.height && !x && !y &&
              w === view.width && h === view.height) {
            ctx.putImageData(image, 0, 0);
            return;
          }
          if (bitmap?.width !== cols || bitmap?.height !== rows)
            bitmap = new OffscreenCanvas(cols, rows);
          bitmap.getContext("2d").putImageData(image, 0, 0);
          ctx.imageSmoothingEnabled = false;
          ctx.drawImage(bitmap, x, y, w, h);
        },
        box: (x, y, w, h, r, g, b) => {
          ctx.fillStyle = color(r, g, b);
          ctx.fillRect(x, y, w, h);
        },
        circle: (x, y, radius, r, g, b) => {
          ctx.fillStyle = color(r, g, b);
          ctx.beginPath();
          ctx.arc(x, y, Math.max(0, radius), 0, Math.PI * 2);
          ctx.fill();
        },
        line: (x, y, x2, y2, width = 2, r, g, b) => {
          ctx.strokeStyle = color(r, g, b);
          ctx.lineWidth = width;
          ctx.beginPath();
          ctx.moveTo(x, y);
          ctx.lineTo(x2, y2);
          ctx.stroke();
        },
        triangle: (x, y, x2, y2, x3, y3, r, g, b) => {
          ctx.fillStyle = color(r, g, b);
          ctx.beginPath();
          ctx.moveTo(x, y);
          ctx.lineTo(x2, y2);
          ctx.lineTo(x3, y3);
          ctx.closePath();
          ctx.fill();
        },
        write: (text, x, y, size = 32, r, g, b) => {
          ctx.fillStyle = color(r, g, b);
          ctx.font = `${size}px monospace`;
          ctx.textBaseline = "top";
          ctx.fillText(String(text), x, y);
        },
        textWidth: (text, size = 32) => {
          ctx.font = `${size}px monospace`;
          return ctx.measureText(String(text)).width;
        },
        tone: (hz, seconds = 0.12) => {
          if (panel) {
            if (sounds.length < 32) sounds.push(["tone", Number(hz), Number(seconds)]);
            return;
          }
          postMessage({
            type: "tone",
            hz: Number(hz),
            seconds: Number(seconds),
          });
        },
        sample(name, offset = 0, duration = 2, volume = 0.5) {
          (panel || self).postMessage({type:"sample", name, offset, duration, volume});
        },
        asset: fileURL,
        screen: () => "game",
        players: () => [],
      });
      mod = await import(fileURL(game.manifest.entry));
      call("boot");
      running = true;
      (panel || self).postMessage({ type: "ready", ...(api.sharedDisplay && {sharedDisplay:true}) });
      if (panel) return;
      previous = performance.now();
      frame();
    } catch (e) {
      fault(e);
    }
  };
}
export function frameBootstrap(workerSource) {
  const canvas = document.createElement("canvas");
  canvas.style.cssText =
    "width:100%;height:100%;display:block;touch-action:none;image-rendering:pixelated";
  document.body.append(canvas);
  document.body.style.cssText = "margin:0;overflow:hidden;background:#230f3c";
  let pixelScale = 1,
    worker,
    port,
    audio,
    keys = new Set(),
    pointer = { x: 0, y: 0, down: false, active: false };
  function unlock() {
    if (!audio) audio = new AudioContext();
    if (audio.state === "suspended") void audio.resume();
  }
  let pads = [], inputTimer;
  const sendInput = (cancel = false) => {
    worker?.postMessage({ type: "input", pointer, keys: [...keys], pads, cancel });
  };
  // A touch-only game needs no polling timer. WebKit can also deny
  // gamepad access in this frame, so keep it off the pointer path.
  const pollPads = () => {
    try {
      pads = [...navigator.getGamepads()]
        .filter(Boolean)
        .map((p) => ({
          connected: true,
          down: p.buttons.flatMap((b, i) =>
            b.pressed
              ? [
                  [
                    "A",
                    "B",
                    "X",
                    "Y",
                    "LeftShoulder",
                    "RightShoulder",
                    "LeftTrigger",
                    "RightTrigger",
                    "View",
                    "Menu",
                    "LeftStick",
                    "RightStick",
                    "ArrowUp",
                    "ArrowDown",
                    "ArrowLeft",
                    "ArrowRight",
                  ][i],
                ]
              : [],
          ),
          leftX: p.axes[0] || 0,
          leftY: -(p.axes[1] || 0),
          rightX: p.axes[2] || 0,
          rightY: -(p.axes[3] || 0),
        }));
    } catch { pads = []; }
    if (pads.length) {
      if (!audio && pads.some(p => p.down.length)) unlock();
      inputTimer ??= setInterval(pollPads, 100);
    } else if (inputTimer != null) {
      clearInterval(inputTimer);
      inputTimer = undefined;
    }
    sendInput();
  };
  const point = (e) => {
    pointer = {
      x: (e.clientX / innerHeight) * 1080,
      y: (e.clientY / innerHeight) * 1080,
      active: true,
      down:
        e.type === "pointerdown"
          ? true
          : e.type === "pointerup" || e.type === "pointercancel"
            ? false
            : pointer.down,
    };
    sendInput(e.type === "pointercancel");
  };
  for (const type of [
    "pointerdown",
    "pointerup",
    "pointermove",
    "pointercancel",
  ])
    canvas.addEventListener(type, point);
  canvas.addEventListener("pointerdown", (e) => {
    canvas.setPointerCapture(e.pointerId);
    unlock();
  });
  addEventListener("keydown", (e) => {
    e.preventDefault();
    unlock();
    keys.add(e.code);
    sendInput();
  });
  addEventListener("keyup", (e) => {
    keys.delete(e.code);
    sendInput();
  });
  addEventListener("blur", () => {
    keys.clear();
    pointer.down = false;
    sendInput(true);
  });
  const width = () => Math.max(1, Math.round(innerWidth / pixelScale));
  const height = () => Math.max(1, Math.round(innerHeight / pixelScale));
  addEventListener("resize", () =>
    worker?.postMessage({
      type: "size",
      width: width(),
      height: height(),
    }),
  );
  addEventListener("message", (e) => {
    if (e.source !== parent || e.data?.type !== "start" || port || !e.ports[0])
      return;
    pixelScale = e.data.pixelScale === 2 ? 2 : 1;
    port = e.ports[0];
    worker = new Worker(
      URL.createObjectURL(
        new Blob([`(${workerSource})()`], { type: "text/javascript" }),
      ),
      { name: "AC .oskie game" },
    );
    // Decode only short, bundled clips inside this opaque frame. A worker
    // can post its own messages, so constrain every field at the receiver.
    const files = e.data.bundle.files, clips = new Map();
    let playing = 0;
    async function sample({name,offset,duration,volume}) {
      if (!audio || playing >= 8 || typeof name !== "string" ||
          !Object.hasOwn(files, name) || ![offset,duration,volume].every(Number.isFinite) ||
          offset < 0 || duration <= 0 || duration > 2 || volume <= 0 || volume > 1) return;
      const file = files[name];
      if (file.type !== "audio/mpeg" || !file.base64 || file.base64.length > 300000) return;
      if (!clips.has(name)) {
        if (clips.size >= 4) return;
        const bytes = Uint8Array.from(atob(file.base64), c => c.charCodeAt(0));
        clips.set(name, audio.decodeAudioData(bytes.buffer).catch(() => null));
      }
      playing++;
      const buffer = await clips.get(name);
      if (!buffer || buffer.duration > 30 || offset >= buffer.duration || audio.state === "closed") {
        playing--;
        return;
      }
      const source = audio.createBufferSource(), gain = audio.createGain();
      source.buffer = buffer;
      gain.gain.value = volume;
      source.connect(gain).connect(audio.destination);
      source.onended = () => {
        source.disconnect();
        gain.disconnect();
        playing--;
      };
      source.start(audio.currentTime, offset, duration);
    }
    worker.onmessage = ({ data: d }) => {
      if (d.type === "sample") void sample(d);
      if (["ready", "frame", "error"].includes(d.type)) port.postMessage(d);
      if (
        d.type === "cursor" &&
        ["default", "none", "crosshair", "pointer"].includes(d.name)
      )
        canvas.style.cursor = d.name;
      if (
        d.type === "tone" &&
        audio &&
        Number.isFinite(d.hz) &&
        Number.isFinite(d.seconds)
      ) {
        const osc = audio.createOscillator(),
          gain = audio.createGain();
        osc.frequency.value = Math.max(20, Math.min(20000, d.hz));
        gain.gain.setValueAtTime(0.05, audio.currentTime);
        gain.gain.exponentialRampToValueAtTime(
          0.001,
          audio.currentTime + Math.max(0.01, Math.min(2, d.seconds)),
        );
        osc.connect(gain).connect(audio.destination);
        osc.start();
        osc.stop(audio.currentTime + Math.max(0.01, Math.min(2, d.seconds)));
      }
    };
    worker.onerror = (e) =>
      port.postMessage({
        type: "error",
        error: e.message || "Game worker could not start.",
      });
    port.onmessage = ({ data: d }) => {
      if (d.type === "capture") worker.postMessage(d);
    };
    canvas.width = Math.min(1280, width());
    canvas.height = Math.round(
      (canvas.width * height()) / width(),
    );
    const offscreen = canvas.transferControlToOffscreen();
    worker.postMessage(
      { type: "start", canvas: offscreen, bundle: e.data.bundle },
      [offscreen],
    );
    addEventListener("gamepadconnected", pollPads);
    addEventListener("gamepaddisconnected", pollPads);
    pollPads();
    addEventListener("pagehide", () => {
      clearInterval(inputTimer);
      worker.terminate();
      port.close();
      if (audio && audio.state !== "closed") void audio.close();
    }, { once: true });
  });
}
export function sandboxDocument(nonce) {
  const source =
    `(${frameBootstrap.toString()})(${JSON.stringify(gameWorker.toString())})`.replace(
      /<\//g,
      "<\\/",
    );
  return `<!doctype html><html><head><meta charset="utf-8"><meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'nonce-${nonce}' blob:; worker-src blob:; img-src blob: data:; media-src blob:; style-src 'unsafe-inline'; connect-src 'none'; base-uri 'none'; form-action 'none'"></head><body><script nonce="${nonce}">${source}</script></body></html>`;
}
