// Oskie, 26.11.29
// A published .oskie game at an AC address: `oskie letter-thief`
// (aesthetic.computer/oskie~letter-thief). With no name, the shelf of them.

// The page at /oskie/ plays the game (its sandbox, its sound, its pads), so
// it is framed here whole. It finds the game by name itself: an example, a
// published game's file name, or a game's 32-letter id.
const LABEL_ROWS = 22; // the corner label's rows (SCREEN.md), left to the canvas

export function boot({ params, screen, dom: { html } }) {
  const name = /^[a-z0-9-]{2,32}$/.test(params[0] || "") ? params[0] : "";
  const src = name ? `/oskie/?game=${name}` : "/oskie/?browse=all";
  // The frame begins under the label, and the layer it lies in lets a tap
  // on the label through, so the way back is still there.
  const top = `calc(100vw / ${screen.width} * ${LABEL_ROWS})`;
  html`<style>
      #content { pointer-events: none; }
      #content iframe { position: absolute; left: 0; top: ${top}; width: 100%;
        height: calc(100% - ${top}); border: 0; pointer-events: auto; }
    </style>
    <iframe title="${name || "oskie games"}" src="${src}"
      allow="autoplay; gamepad; fullscreen"></iframe>`;
}

// The page's own ground, so the label's strip and the frame are one sheet.
export function paint({ wipe }) {
  wipe(26, 26, 46);
  return false;
}

export function meta({ params }) {
  return {
    title: params?.[0] ? `${params[0]} · oskie` : "oskie",
    desc: "Play a published .oskie game.",
  };
}
