import { LAK_THEMES, temaTick } from "./common/laklok-tema.mjs";
import { mix } from "../lib/sky-paper.mjs";
import { layoutPixelControls, paintPixelDocument, pixelControlColors } from "../lib/ui/pixel-controls.mjs";

const hudHeight = 22; // AC owns the corner label and its pointer gestures here.
let doc, layout, pending, place, palette;
export function sackPalette(tema) {
  return {
    ...pixelControlColors,
    ground: tema.bg, stripe: tema.stripeB,
    bg: mix(tema.stripeA, [30, 19, 25], 0.52),
    rule: mix(tema.stripeB, [255, 219, 170], 0.42),
  };
}
let view = { scroll: 0, focus: 0 };

export function meta({ params }) {
  return {
    title: params[0] ? `sack ${params[0]} - aesthetic.computer` : "sack - aesthetic.computer",
    desc: "A shareable directory of files that do not expire.",
  };
}

export function boot({ params, dom }) {
  const { html } = dom;
  place = dom.placeControls;
  palette = sackPalette(LAK_THEMES.himmel);
  doc = layout = pending = undefined;
  view = { scroll: 0, focus: 0 };
  const code = /^[a-z0-9]{1,12}$/i.test(params[0] || "") ? params[0] : "";
  html`
    <link rel="stylesheet" href="/aesthetic.computer/sack/style.css">
    <a class="sack-corner-link" href="/prompt">Return to AC prompt</a>
    <main id="sack" lang="en" data-native-controls tabindex="-1" data-code="${code}" aria-labelledby="sack-title">
      <div class="sack-wrap">
        <nav aria-label="Sack navigation">
          <a class="sack-brand" href="/sack">Sack</a>
        </nav>
        <header>
          <h1 id="sack-title" tabindex="-1">Sack</h1>
          <p id="sack-meta"></p>
          <div class="actions" id="sack-tools"></div>
        </header>
        <p role="status" id="sack-status">Opening Sack…</p>
        <p role="alert" id="sack-error"></p>
        <section id="sack-upload" aria-label="Upload files" hidden>
          <button type="button" class="upload">Upload files</button>
          <span id="sack-drop-hint"></span>
          <input type="file" multiple hidden>
        </section>
        <ul id="sack-transfers" aria-label="Uploads"></ul>
        <section id="sack-files" aria-labelledby="sack-files-title" hidden>
          <h2 id="sack-files-title">Files</h2>
          <ul class="file-list"></ul>
        </section>
        <section id="sack-storage" aria-labelledby="sack-storage-title" hidden>
          <h2 id="sack-storage-title">Your space</h2>
          <p></p><meter aria-label="Storage used"></meter>
          <ul aria-label="Your other sacks"></ul>
        </section>
        <div id="sack-manage"></div>
      </div>
    </main>
    <script src="/aesthetic.computer/sack/ui.mjs"></script>
  `;
}

export function paint(api) {
  const top = Math.max(0, Math.min(api.screen.height - 1, hudHeight + (api.display?.safeTop || 0)));
  if (doc && (!layout || layout.top !== top)) {
    layout = layoutPixelControls(api, doc);
    layout.top = top;
    pending = { revision: doc.revision, height: layout.height, top,
      boxes: layout.boxes.map(({ key, x, y, w, h, size, lineH, inset, glyph, lines }) =>
        ({ key, x, y, w, h, size, lineH, textX: inset + glyph, textY: Math.max(0, Math.floor((h - lines.length * lineH) / 2)) })) };
  }
  paintPixelDocument(api, layout, doc, view, palette, top);
  return false;
}

export function sim({ signal, needsPaint }) {
  if (temaTick("himmel", needsPaint)) {
    palette = sackPalette(LAK_THEMES.himmel);
    needsPaint();
  }
  if (!pending) return;
  if (place) place(pending);
  else signal({ type: "dom:place-controls", content: pending }); // Older cached runtime.
  pending = undefined;
}

export function act({ event, hud, net, jump, store, needsPaint }) {
  if (event.is("reframed")) { layout = undefined; needsPaint(); }
  if (!event.is("signal")) return;
  for (const message of event.signal) {
    if (message.type === "native-controls:document") {
      doc = message;
      layout = undefined;
      needsPaint();
    } else if (message.type === "native-controls:view") {
      view = message;
      needsPaint();
    } else if (message.type === "sack:created") {
      hud.label("sack " + message.code);
      net.rewrite("sack~" + message.code);
    } else if (message.type === "sack:login") {
      store["prompt:splash"] = true;
      jump("prompt");
    }
  }
}
