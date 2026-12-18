// Painting, 2023.8.17.18.58.39
// View the finished PNG. Load the recording only on request.
import { recordingFrames } from "../lib/painting-playback.mjs";

let finalPainting, interim, handle, imageCode, recordingCode, paintingCode, slug;
let showMode, isNuked, zoomed, keyZoom, scrubbing, imageBox, barY, timeline;
let frames, stepIndex, running, nextStepAt, loadingRecord, printing;
let buttons, buttonPadding, ellipsisTicker;
let codeAbortController, metadataAbortController, visit = 0;
let lastBroadcastedCode, pendingBroadcast, broadcastFocusListenerAttached = false;

function boot({
  system, params, colon, get, net, hud, gizmo, query, hash,
  send, store, jump: apiJump, needsPaint, notice,
}) {
  const current = ++visit;
  showMode = colon[0] === "show";
  const snapshot = "icon" in query || "preview" in query;
  finalPainting = handle = imageCode = recordingCode = paintingCode = slug = null;
  isNuked = running = loadingRecord = printing = zoomed = keyZoom = scrubbing = false;
  imageBox = buttons = timeline = null;
  frames = [];
  stepIndex = -1;
  interim = "Fetching";
  ellipsisTicker = new gizmo.EllipsisTicker();
  lastBroadcastedCode = pendingBroadcast = undefined;
  if (showMode) hud.labelBack();

  const normalizeCode = (value) =>
    typeof value === "string" ? value.replace(/^#/, "").trim() : "";

  const updatePaintingMeta = ({ code, handle: rawHandle, slug: slugCode }) => {
    if (!code || !slugCode || !send) return;
    const normalizedCode = normalizeCode(code);
    if (!normalizedCode) return;

    const normalizedHandle = (rawHandle || "anon").replace(/^@+/, "") || "anon";
    const hasHandle = normalizedHandle !== "anon" && normalizedHandle.length > 0;
    const displayHandle = hasHandle ? `@${normalizedHandle}` : "Anonymous";
    const title = `#${normalizedCode} • Aesthetic Computer`;
    const desc = `Painting #${normalizedCode}${
      hasHandle ? ` by ${displayHandle}` : ""
    } on Aesthetic Computer`;

    // Use painting code for uniform URLs
    const image = `/api/pixel/2048:conform/${normalizedCode}.png`;

    if (typeof window !== "undefined") {
      window.acSTARTING_PAINTING_META = {
        code: normalizedCode,
        handle: normalizedHandle,
        slug: slugCode,
        title,
        desc,
        description: desc,
        image,
      };
    }

    send({
      type: "meta",
      content: {
        title,
        desc,
        img: {
          og: image,
          twitter: image,
        },
      },
    });
  };

  function scheduleBroadcastOnFocus(payload) {
    pendingBroadcast = payload;
    if (typeof window === "undefined") return;
    if (!broadcastFocusListenerAttached) {
      broadcastFocusListenerAttached = true;
      window.addEventListener(
        "focus",
        () => {
          broadcastFocusListenerAttached = false;
          const pending = pendingBroadcast;
          pendingBroadcast = null;
          if (pending) {
            performBroadcast(pending);
          }
        },
        { once: true },
      );
    }
  }

  function performBroadcast({ normalizedCode, codeOnly, targetPath }) {
    try {
      lastBroadcastedCode = normalizedCode;

      send({
        type: "rewrite-url-path",
        content: {
          path: targetPath,
          historical: false,
        },
      });

      if (typeof window !== "undefined") {
        try {
          if (window.location.hash !== normalizedCode) {
            window.location.hash = normalizedCode;
          }
          window.acSTARTING_HASH = codeOnly;
        } catch (err) {
          console.warn(
            "⚠️ Unable to update window hash for painting code",
            normalizedCode,
            err,
          );
        }
      }

      send({
        type: "post-to-parent",
        content: { type: "url:updated", slug: normalizedCode },
      });
    } catch (err) {
      console.warn("⚠️ Failed to broadcast painting code", normalizedCode, err);
    }
  }

  function broadcastPaintingCode(rawCode) {
    if (!rawCode) return;

    const normalizedCode = rawCode.startsWith("#") ? rawCode : `#${rawCode}`;
    if (normalizedCode === lastBroadcastedCode) return;

    const codeOnly = normalizedCode.slice(1);
    const targetPath = `/#${codeOnly}`;

    if (typeof document !== "undefined" && !document.hasFocus()) {
      scheduleBroadcastOnFocus({ normalizedCode, codeOnly, targetPath });
      return;
    }

    performBroadcast({ normalizedCode, codeOnly, targetPath });
  }

  function cachePaintingMetadata(record, aliasCodes = []) {
    if (!record || !record.slug) return;

    const canonicalCode = record.code || paintingCode;
    const normalizedHandle = (record.handle || "").replace(/^@+/, "");

    if (!canonicalCode) return;

    const entry = {
      slug: record.slug,
      handle: normalizedHandle,
      code: canonicalCode,
      nuked: record.nuked || false,
    };

    store[`painting-code:${canonicalCode}`] = entry;

    if (Array.isArray(aliasCodes)) {
      aliasCodes.forEach((alias) => {
        if (!alias) return;
        store[`painting-code:${alias}`] = entry;
      });
    }

    if (normalizedHandle) {
      store[`painting-slug:${normalizedHandle}/${record.slug}`] = canonicalCode;
    }

    if (record.handle && record.handle !== normalizedHandle) {
      store[`painting-slug:${record.handle}/${record.slug}`] = canonicalCode;
    }
  }

  async function resolvePaintingMetadataByCode(code) {
    const normalized = normalizeCode(code);
    if (!normalized) return null;

    const cached = store[`painting-code:${normalized}`];
    if (cached?.slug && cached?.handle) {
      const sanitized = {
        slug: cached.slug,
        handle: (cached.handle || "").replace(/^@+/, ""),
        code: cached.code || normalized,
        nuked: cached.nuked || false,
      };
      cachePaintingMetadata(sanitized, [normalized, cached.code]);
      return sanitized;
    }

    try {
      codeAbortController = new AbortController();
      const response = await fetch(`/api/painting-code?code=${encodeURIComponent(normalized)}`, {
        signal: codeAbortController.signal
      });
      if (!response.ok) {
        console.warn(`⚠️ Painting code lookup failed: #${normalized}`, response.status);
        return null;
      }
      const data = await response.json();
      if (data?.status === "wip") return data;
      if (data?.slug && data?.handle) {
        return {
          slug: data.slug,
          handle: (data.handle || "").replace(/^@+/, ""),
          code: data.code || normalized,
          nuked: data.nuked || false,
        };
      }
    } catch (err) {
      if (err.name === 'AbortError') {
        console.log(`🚫 Code lookup cancelled for #${normalized}`);
      } else {
        console.error(`❌ Error fetching painting metadata for #${normalized}:`, err);
      }
    }

    return null;
  }

  async function loadPaintingFromMetadata(record, { aliasCodes = [] } = {}) {
    if (current !== visit) return;
    if (record?.status === "wip") {
      apiJump(`wip~${record.code}`);
      return;
    }
    if (!record || !record.slug || !record.handle) {
      interim = "Painting not found";
      return;
    }

    const canonicalCode = record.code || normalizeCode(aliasCodes[0]);
    if (canonicalCode) {
      paintingCode = canonicalCode;
      hud.label(`#${paintingCode}`);

      broadcastPaintingCode(`#${paintingCode}`);
    }

    cachePaintingMetadata(record, aliasCodes);
    updatePaintingMeta({
      code: canonicalCode,
      handle: record.handle || "anon",
      slug: record.slug,
    });

    handle = record.handle || "anon";

    // A short code is the stable resolver route. A user painting's stored slug
    // is already fully qualified (auth0|…/painting/…), and passing it through
    // get.painting() produces an invalid /media/paintings/<full-slug> URL.
    imageCode = canonicalCode || record.slug;

    // Anonymous recordings have their own object slug. Signed-in recordings
    // share the PNG's timestamp under /@handle/painting/<timestamp>.zip.
    if (record.slug && record.slug.includes(':')) {
      const [, combinedRecordingCode] = record.slug.split(':');
      // An anonymous recording has a separate object name. The #code
      // resolves both objects, including on hosts without a slug fallback.
      recordingCode = combinedRecordingCode ? canonicalCode || combinedRecordingCode : null;

    } else {
      const timestamp = record.slug?.split("/").at(-1);
      recordingCode = handle !== "anon" && /^\d{4}(?:\.\d{1,3}){6}$/.test(timestamp || "")
        ? timestamp : null;
    }

    isNuked = record.nuked || false; // Capture nuked state from metadata

    startLoadingPainting();
  }

  function startLoadingPainting() {
    if (!imageCode) {
      interim = "No painting found";
      return;
    }
    // print() accepts an existing pixel path. Never upload an undefined
    // buffer or treat a short code as the artist's timestamp.
    slug = paintingCode ? paintingCode + ".png" : slug;
    net.waitForPreload();
    get.painting(imageCode).by(handle).then(({ img }) => {
      if (current !== visit) return;
      if (!img) throw new Error("Missing image");
      finalPainting = img;
      if (showMode && recordingCode && !snapshot) startPlayback({ get, needsPaint, notice }, "toggle");
    }).catch(() => {
      if (current === visit) interim = "Could not load " + (paintingCode ? "#" + paintingCode : "painting");
    }).finally(() => {
      net.preloaded();
      if (current === visit) needsPaint();
    });
  }

  function bootstrapFromCode(rawCode) {
    const normalized = normalizeCode(rawCode);
    if (!normalized) return;

    paintingCode = normalized;
    hud.label(`#${normalized}`);

    interim = "Fetching";
    broadcastPaintingCode(`#${normalized}`);

    resolvePaintingMetadataByCode(normalized)
      .then((metadata) => {
        if (current !== visit) return;
        if (!metadata) {
          console.error(`❌ Painting not found for code: #${normalized}`);
          interim = `Painting #${normalized} not found`;
          return;
        }
        return loadPaintingFromMetadata(metadata, { aliasCodes: [normalized] });
      })
      .catch((err) => {
        if (current !== visit) return;
        console.error(`❌ Error loading painting for code: #${normalized}`, err);
        interim = `Error loading #${normalized}`;
      });
  }

  // Try to get hash code from either hash param or params[0] if it's a short code
  let initialHashCode = normalizeCode(hash);

  // If no hash but params[0] exists and looks like a short code (not a timestamp or @handle)
  if (!initialHashCode && params[0]?.length > 0) {
    const param = params[0];
    // Check if it's a short code: doesn't start with @ and isn't a timestamp format
    if (!param.startsWith('@') && !param.match(/^\d{4}\.\d{1,2}\.\d{1,2}/)) {
      initialHashCode = normalizeCode(param);
    }
  }

  if (initialHashCode) {
    bootstrapFromCode(initialHashCode);
  } else if (params[0]?.length > 0) {
    ({ slug, handle, imageCode, recordingCode } = paintingSource(params[0]));

    startLoadingPainting();

    const metadataUrl = `/api/painting-metadata?slug=${imageCode}&handle=${handle || "anon"}`;
    metadataAbortController = new AbortController();
    fetch(metadataUrl, { signal: metadataAbortController.signal })
      .then((res) => {
        return res.ok ? res.json() : null;
      })
      .then((data) => {
        if (current !== visit) return;
        if (data?.code) {
          isNuked = !!data.nuked;
          needsPaint();
          paintingCode = data.code;
          // Check if we loaded via timestamp route (e.g., @handle/2025.07.28...)
          const loadedViaTimestamp = imageCode && imageCode.match(/^\d{4}\.\d{1,2}\.\d{1,2}\.\d{1,2}\.\d{1,2}\.\d{1,2}/);
          if (loadedViaTimestamp) {
            // Keep the @handle/timestamp format in the label
            const displayHandle = handle && handle !== "anon" ? `@${handle}` : "";
            const label = displayHandle ? `${displayHandle}/${imageCode}` : imageCode;
            hud.label(label);
          } else {
            // Show the short code for non-timestamp routes

            hud.label(`#${paintingCode}`);
            broadcastPaintingCode(`#${paintingCode}`);
          }
          cachePaintingMetadata(
            { slug: imageCode, handle: handle || "anon", code: paintingCode, nuked: isNuked },
            [paintingCode],
          );
          updatePaintingMeta({
            code: paintingCode,
            handle: handle || "anon",
            slug: imageCode,
          });
        }
      })
      .catch((err) => {
        if (err.name === 'AbortError') {
          console.log("🚫 Metadata fetch cancelled");
        } else {
          console.log("⚠️ No painting code available:", err);
        }
      });
  } else {
    const dropped = system.nopaint.droppedRecord;
    if (dropped) {
      delete system.nopaint.droppedRecord;
      frames = recordingFrames(dropped);
      finalPainting = frames.at(-1)?.painting;
    } else {
      finalPainting = system.painting;
      frames = recordingFrames(system.nopaint.record || [], finalPainting);
    }
    if (finalPainting) {
      stepIndex = frames.length - 1;
      if (showMode && !snapshot) control("toggle");
    } else interim = "No painting yet";
  }
}

const stepMs = 160;

function control(action) {
  const last = frames.length - 1;
  if (last < 1) return;
  if (action === "toggle") {
    running = !running;
    if (running && stepIndex === last) stepIndex = 0;
    nextStepAt = Date.now() + stepMs;
  } else {
    running = false;
    const target = action === "prev" ? stepIndex - 1 : action === "next" ? stepIndex + 1 : action;
    stepIndex = Math.min(last, Math.max(0, target));
  }
}

async function startPlayback({ get, needsPaint, notice }, action) {
  if (loadingRecord) return;
  if (frames.length < 2 && recordingCode) {
    const current = visit;
    loadingRecord = true;
    needsPaint();
    try {
      const record = await get.painting(recordingCode, { record: true }).by(handle);
      if (current !== visit) return;
      frames = recordingFrames(record, finalPainting);
      stepIndex = frames.length - 1;
      if (stepIndex < 1) {
        recordingCode = null;
        if (!showMode) notice("No recording");
      }
    } catch {
      if (current !== visit) return;
      if (!showMode) notice("Could not load recording", ["yellow", "maroon"]);
    } finally {
      if (current === visit) loadingRecord = false;
    }
  }
  control(action);
  needsPaint();
}

// Group playback on the left and actions on the right. The timeline and the
// step label belong to the controls, outside the image and its zoom target.
function layoutControls($) {
  const { ink, screen, ui } = $;
  if (showMode) {
    barY = screen.height;
    return;
  }
  // On a phone use the available height for two rows and larger hit areas.
  // Keep a single compact row on short windows where it buys image space.
  const portrait = screen.width >= 160 && screen.width < 340 &&
    screen.height >= 240 && screen.height > screen.width;
  const small = !portrait && (screen.width < 340 || screen.height < 130);
  const gap = small ? 2 : portrait ? 3 : 5;
  const inset = 18; // Leave the host pause control clear.
  const padding = small ? 0 : portrait ? (screen.width < 180 ? 2 : 5) : 4;
  const make = (text, playback = false) => small ? new ui.TextButtonSmall(text)
    : new ui.TextButton(text, undefined, undefined, portrait && playback ? 6 : padding);
  if (!buttons || buttonPadding !== padding) {
    buttonPadding = padding;
    buttons = { playWidth: make("Pause", true).width, printWidth: make("Print").width };
  }
  const ready = frames.length > 1;
  const playable = ready || !!recordingCode;
  const button = (key, text, available, disabled = false) => {
    if (!available) {
      buttons[key] = null;
      return;
    }
    const b = buttons[key] ||= make(text, key === "prev" || key === "play" || key === "next");
    b.disabled = disabled;
    if (b.txt !== text) b.reposition({}, text);
    return b;
  };
  const left = [
    button("prev", "<", playable, loadingRecord || (ready && stepIndex === 0)),
    button("play", loadingRecord ? "..." : running ? "Pause" : "Play", playable, loadingRecord),
    button("next", ">", playable, !ready || stepIndex === frames.length - 1),
  ].filter(Boolean);
  const right = [
    button("download", "Download", true),
    button("comment", "Comment", paintingCode && !isNuked),
    button("print", printing ? "..." : "Print", slug, printing),
  ].filter(Boolean);
  // Keep all hit targets still as Play changes to Pause and the step number grows.
  const slot = b => b === buttons.play ? buttons.playWidth : b === buttons.print ? buttons.printWidth : b.width;
  const span = list => list.reduce((x, b) => x + slot(b) + gap, 0);
  const count = ready ? `${stepIndex + 1}/${frames.length}` : "";
  const separate = playable && (portrait || span(left) + span(right) + inset + gap + 7 * 4 > screen.width);
  const row = Math.max(right[0].height, left[0]?.height || 0) + gap;
  const bottom = screen.height - row;
  const top = bottom - (separate ? row : 0);
  barY = top - (playable ? 9 : gap);
  timeline = ready ? { x: gap, y: barY, w: screen.width - 2 * gap } : null;
  return () => {
    ink(15).box(0, barY, screen.width, screen.height - barY);
    if (ready) {
      const width = timeline.w;
      const x = gap + Math.round((width - 1) * stepIndex / (frames.length - 1));
      ink(72).box(gap, barY + 3, width, 2);
      ink(245, 170, 255).box(gap, barY + 3, x - gap, 2).box(x - 1, barY + 1, 3, 6);
    }
    const scheme = [20, 140, 255];
    const active = [[57, 30, 65], [222, 146, 255], [255, 224, 255]];
    function draw(list, x, y) {
      for (const b of list) {
        b.reposition({ x, y: y + Math.floor((row - gap - b.height) / 2) });
        b.paint($, b === buttons.play ? active : scheme);
        x += slot(b) + gap;
      }
      return x;
    }
    const x = draw(left, inset, top);
    const rightEdge = screen.width - span(right);
    draw(right, rightEdge, bottom);
    const room = (separate ? screen.width : rightEdge) - x - gap;
    const label = frames[stepIndex]?.label;
    const artist = handle && handle !== "anon" ? "@" + handle : "";
    const detail = count && label ? count + "  " + label : artist;
    const caption = detail.length * 4 <= room ? detail : count;
    if (caption && caption.length * 4 <= room) {
      ink(211).write(caption, { x, y: top + Math.floor((row - gap - 7) / 2) }, undefined, undefined, false, "MatrixChunky8");
    }
  };
}

function paint($) {
  const { screen, wipe, ink, paste, pen } = $;
  wipe(0);
  if (!finalPainting) {
    const dots = interim === "Fetching" ? ellipsisTicker.text($.help.repeat) : "";
    ink(255).write(interim + dots, { center: "xy" });
    return interim === "Fetching";
  }
  const p = frames[stepIndex]?.painting || finalPainting;
  // Measure the controls before fitting the image. Draw them last when
  // magnifying so a drag over the footer cannot cover the controls.
  const drawControls = layoutControls($);
  // A centered painting can use the full height between the two corner
  // controls. This preserves 1:1 pixels even in a short desktop window.
  const side = (screen.width - p.width * barY / p.height) / 2;
  const top = showMode || side >= 96 ? 0 : 20;
  const space = Math.max(1, barY - top - (top ? 4 : 0));
  const fit = Math.min(Math.max(1, screen.width - 8) / p.width, space / p.height);
  const scale = fit < 1 ? fit : Math.floor(fit);
  const w = Math.round(p.width * scale), h = Math.round(p.height * scale);
  const x = Math.floor((screen.width - w) / 2), y = top + Math.floor((space - h) / 2);
  imageBox = { x, y, w, h };
  if (keyZoom || (pen && zoomed)) {
    const z = Math.max(1, 2 * scale);
    const focus = pen && (zoomed || onImage(pen)) ? pen : { x: x + w / 2, y: y + h / 2 };
    paste(p, Math.round(focus.x - (focus.x - x) * z / scale),
      Math.round(focus.y - (focus.y - y) * z / scale), z);
  } else paste(p, x, y, scale);
  drawControls?.();
  return false;
}

function onImage({ x, y }) {
  return imageBox && x >= imageBox.x && x < imageBox.x + imageBox.w &&
    y >= imageBox.y && y < imageBox.y + imageBox.h;
}

function act($) {
  const { event: e, needsPaint, net, print, download, canShare } = $;
  if (!finalPainting) return;
  if (e.is("reframed")) {
    scrubbing = zoomed = keyZoom = false;
    needsPaint();
    return;
  }

  if (e.is("keyboard:up:z") || (e.is("keyboard:down:z") && !e.meta && !e.ctrl && !e.alt)) {
    keyZoom = e.is("keyboard:down:z");
    needsPaint();
    return;
  }
  if (e.is("lift:1")) {
    scrubbing = zoomed = false;
    needsPaint();
  }
  if (e.is("touch:1") && timeline && e.y >= timeline.y && e.y < timeline.y + 9) scrubbing = true;
  if (scrubbing && (e.is("touch:1") || e.is("draw:1"))) {
    control(Math.round((e.x - timeline.x) * (frames.length - 1) / Math.max(1, timeline.w - 1)));
    needsPaint();
    return;
  }
  if (e.is("touch:1") && onImage(e)) zoomed = true;
  if (zoomed) {
    needsPaint();
    return;
  }

  const play = action => startPlayback($, action);
  if (e.is("keyboard:down:space") && !e.repeat) play("toggle");
  if (e.is("keyboard:down:arrowleft")) play(e.shift ? 0 : "prev");
  if (e.is("keyboard:down:arrowright")) play(e.shift ? Infinity : "next");
  if (e.is("keyboard:down:end") && frames.length) play(Infinity);
  if (showMode || !buttons) return;

  const save = () => {
    const id = paintingCode || imageCode;
    download(id ? `painting-${id}.png` : "painting.png", finalPainting, { scale: 1, sharing: canShare });
  };
  if (e.is("keyboard:down:d") && !e.repeat && !e.meta && !e.ctrl && !e.alt) save();
  if (e.is("touch") || e.is("move") || e.is("lift") || e.is("draw")) needsPaint();
  buttons.play?.act(e, () => play("toggle"));
  buttons.prev?.act(e, () => play("prev"));
  buttons.next?.act(e, () => play("next"));
  buttons.download?.act(e, save);
  buttons.comment?.act(e, () => {
    net.web(`https://aesthetic.computer/mime/#/media/painting/${encodeURIComponent(paintingCode)}?comment=1`);
  });
  buttons.print?.act(e, async () => {
    if (printing) return;
    const current = visit;
    printing = true;
    needsPaint();
    try {
      await print(slug);
    } finally {
      if (current === visit) {
        printing = false;
        needsPaint();
      }
    }
  });
}

function sim({ clock, needsPaint }) {
  if (running && !zoomed && !keyZoom && Date.now() >= nextStepAt) {
    if (stepIndex < frames.length - 1) stepIndex++;
    else if (showMode) stepIndex = 0;
    if (stepIndex === frames.length - 1 && !showMode) running = false;
    nextStepAt = Date.now() + (stepIndex === frames.length - 1 ? 2000 : stepMs);
    needsPaint();
  }
  if (!finalPainting) ellipsisTicker?.update(clock?.time());
}

function leave() {
  visit++;
  codeAbortController?.abort();
  metadataAbortController?.abort();
  codeAbortController = metadataAbortController = pendingBroadcast = null;
  running = false;
  frames = [];
  finalPainting = buttons = null;
}

// 📰 Meta
function meta({ params, hash }) {
  // Handle painting codes (#code)
  if (hash && hash.length > 0) {
    const normalized = hash.replace(/^#/, "");
    return {
  title: `#${normalized} • Aesthetic Computer`,
  desc: `Painting #${normalized} on Aesthetic Computer`,
    };
  }

  // Handle regular params (slug/handle)
  if (params[0]) {
    const { slug, handle } = paintingSource(params[0]);
    return {
      title: `painting · ${slug.replace(".png", "")}`,
      desc: handle
        ? `A pixel painting by ${handle}.`
        : `An anonymous pixel painting.`,
    };
  } else {
    return {
      title: "painting",
      desc: "View any aesthetic.computer painting.",
    };
  }
}

// 🖼️ Preview
function preview({ ink, screen, paste, wipe, resolution }) {
  // Render a custom thumbnail image.
  if (finalPainting) {
    resolution(finalPainting.width, finalPainting.height, 0);
    const x = screen.width / 2 - finalPainting.width / 2;
    const y = screen.height / 2 - finalPainting.height / 2;
    paste(finalPainting, x, y);
    ink().box(x, y, finalPainting.width, finalPainting.height, "outline");
  } else {
    wipe();
  }
}

// 🪷 Icon
function icon($) {
  preview($);
}

export { boot, paint, sim, act, leave, meta, preview, icon };

function paintingSource(source) {
  if (source.includes("@")) {
    const [user, imageCode] = source.split("/");
    return { handle: user.replace(/^@/, ""), imageCode, recordingCode: imageCode,
      slug: user + "/painting/" + imageCode + ".png" };
  }
  const [imageCode, recordingCode] = source.split(":");
  return { handle: "anon", imageCode, recordingCode, slug: imageCode + ".png" };
}
