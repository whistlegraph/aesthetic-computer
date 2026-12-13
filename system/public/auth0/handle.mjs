// A handle in its owner's colours, one per character: the same reading the
// chat, the prompt and Aesel give it (/api/handle-colors; where the owner
// chose none, AC's character palette from nom.mjs).
//
//   <span class="ac-handle" data-handle="@jeffrey">@jeffrey</span>
//   import { paintHandles } from "https://aesthetic.computer/auth0/handle.mjs";
//   paintHandles();          // every [data-handle] on the page
//
// The letters are on the page before any colour arrives, so a failed lookup
// only leaves them in the palette.
const PALETTE = [[255, 105, 97], [255, 170, 80], [255, 225, 90], [150, 225, 90], [90, 220, 140], [90, 215, 210], [95, 180, 255], [150, 150, 255], [200, 140, 255], [255, 140, 210]];
const API = "https://aesthetic.computer/api/handle-colors?handle=";

export function characterColors(handle, saved) {
  return Array.from(handle).map((character, index) => {
    const custom = saved?.[index];
    if (custom && [custom.r, custom.g, custom.b].every((n) => Number.isFinite(n) && n >= 0 && n <= 255)) return [custom.r, custom.g, custom.b].map(Math.round);
    const ch = character.toLowerCase();
    if (ch >= "a" && ch <= "z") return PALETTE[(ch.charCodeAt(0) - 97) % 10];
    if (ch >= "0" && ch <= "9") return PALETTE[Number(ch)];
    return character === "@" ? [255, 63, 164] : [220, 180, 255];
  });
}

function draw(element, handle, saved) {
  const colors = characterColors(handle, saved);
  element.replaceChildren(...Array.from(handle).map((character, index) => {
    const span = document.createElement("span");
    span.textContent = character;
    // The ink goes on with the colour, so a light letter is never left bare on
    // a light page when the stylesheet did not load (a loopback sign-in page).
    span.style.cssText = `color: rgb(${colors[index].join(" ")}); -webkit-text-stroke: 0.1em #202019; paint-order: stroke fill`;
    return span;
  }));
  element.setAttribute("aria-label", handle);
}

export async function paintHandle(element, handle = element.dataset.handle || element.textContent.trim()) {
  if (!/^@[a-z0-9][a-z0-9._-]{0,63}$/i.test(handle)) return;
  draw(element, handle, null);
  try {
    const response = await fetch(API + encodeURIComponent(handle.slice(1)), { signal: AbortSignal.timeout(5000) });
    if (response.ok) draw(element, handle, (await response.json()).colors);
  } catch {}
}

export const paintHandles = (root = document) => Promise.all(Array.from(root.querySelectorAll("[data-handle]"), (element) => paintHandle(element)));
