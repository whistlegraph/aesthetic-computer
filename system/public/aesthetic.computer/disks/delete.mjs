// Delete, 26.12.18
// Enter delete sack to choose a sack, or delete sack followed by its code.

import { manageSacks } from "./sack.mjs";
export { act, paint, sim } from "./sack.mjs";

export function boot(api) {
  manageSacks(api, "delete");
}

export function meta() {
  return { title: "Delete a sack", desc: "Move one of your sacks to Trash." };
}
