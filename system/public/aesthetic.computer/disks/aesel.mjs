// A link can fill in a request. Only the person at the prompt can send it.
export function boot({ jump, params = [], colon = [] }) {
  const words = params.join(" ").trim();
  if (!colon.length && words && !/^tui$/i.test(words))
    return jump("prompt~aesel " + words);
  jump("prompt~aesel~!autorun");
}

export const nohud = true;

export function meta() {
  return { title: "Aesel", desc: "Open aesel.app or type aesel <request> for a private AC fix." };
}
