// Sack, 26.11.18
// Share files with one link. Use delete sack to move a sack to Trash.

import { LAK_THEMES, temaTick } from "./common/laklok-tema.mjs";
import { sackPalette } from "./common/sack-palette.mjs";
export { sackPalette };
import { layoutPixelControls, paintPixelDocument } from "../lib/ui/pixel-controls.mjs";

const hudHeight = 22; // AC owns the corner label and its pointer gestures here.
let doc, layout, pending, place, palette;
let view = { scroll: 0, focus: 0 };

export function meta({ params }) {
  return {
    title: params[0] ? `sack ${params[0]} - aesthetic.computer` : "sack - aesthetic.computer",
    desc: "A shareable directory of files that do not expire.",
  };
}

const isCode = code => /^[a-z0-9]{1,12}$/i.test(code);

export function boot({ params, dom }) {
  openSack(dom, "sack", isCode(params[0] || "") ? params[0] : "");
}

// Both prompt lines and their addresses open a review screen. Only an
// explicit choice there can change a sack.
export function manageSacks({ params, dom }, mode) {
  const [kind, code, extra] = params.filter(Boolean);
  const sack = /^(?:(?:https:\/\/)?aesthetic\.computer\/|\/)?sack$/i;
  const valid = (!kind || sack.test(kind)) && (!code || isCode(code)) && !extra;
  openSack(dom, valid ? mode : "invalid", valid && code ? code : "");
}

function openSack(dom, mode, code) {
  const { html } = dom;
  place = dom.placeControls;
  palette = sackPalette(LAK_THEMES.himmel);
  doc = layout = pending = undefined;
  view = { scroll: 0, focus: 0 };
  html`
    <link rel="stylesheet" href="/aesthetic.computer/sack/style.css">
    <a class="sack-corner-link" href="/prompt">Return to AC prompt</a>
    <main id="sack" lang="en" data-native-controls tabindex="-1" data-mode="${mode}" data-code="${code}" aria-labelledby="sack-title">
      <div class="sack-wrap">
        <header>
          <a class="sack-brand" href="/sack" aria-label="Sack home"></a>
          <h1 id="sack-title" tabindex="-1">Sack</h1>
          <p id="sack-meta"></p>
          <div class="actions" id="sack-tools"></div>
        </header>
        <p role="status" id="sack-status">Opening Sack…</p>
        <p role="alert" id="sack-error"></p>
        <ul id="sack-items" aria-labelledby="sack-title" hidden></ul>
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
  if (!api.hud.frameChartBounds()) return false;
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

export function act({ event, hud, net, needsPaint }) {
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
      net.login();
    }
  }
}
