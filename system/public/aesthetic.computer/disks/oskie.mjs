// Oskie, 26.11.29
// A published .oskie game at an AC address: `oskie letter-thief`
// (aesthetic.computer/oskie~letter-thief). With no name, the shelf of them.

// The page at /oskie/ plays the game (its sandbox, its sound, its pads), so
// it is framed here whole. It finds the game by name itself: an example, a
// published game's file name, or a game's 32-letter id.

export function boot({ params, hud, dom: { html } }) {
  const name = /^[a-z0-9-]{2,32}$/.test(params[0] || "") ? params[0] : "";
  // The frame fills the screen and the label lies over the game: the page
  // draws it (`label`), since nothing on AC's canvas shows over a frame, and
  // a tap on it is still the way back to the prompt. (It began under a strip
  // of its own, 2026-12-07, @jeffrey: "it should overlay on top".) The shelf
  // wears its own label in its header.
  hud.label();
  const src = name ? `/oskie/?game=${name}&label=${encodeURIComponent("oskie " + name)}` : "/oskie/?browse=all";
  html`<style>
      #content { pointer-events: none; }
      #content iframe { position: absolute; inset: 0; width: 100%; height: 100%;
        border: 0; pointer-events: auto; }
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
