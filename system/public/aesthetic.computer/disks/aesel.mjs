// Retired in-app editor. Route old piece jumps through the prompt's external link.
export function boot({ jump }) {
  jump("prompt~aesel~!autorun");
}

export const nohud = true;

export function meta() {
  return { title: "Aesel", desc: "Open aesel.app" };
}
