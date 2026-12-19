// Trash, 26.12.18
// Restore a sack and its links or delete it forever to free space.

import { manageSacks } from "./sack.mjs";
export { act, paint, sim } from "./sack.mjs";

export function boot(api) {
  manageSacks(api, "trash");
}

export function meta() {
  return { title: "Trash", desc: "Restore a sack or delete it forever." };
}
