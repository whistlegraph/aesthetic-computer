// 1buts, 26.12.28
// A set of one-button games, one after another, round and round. Each ends
// the moment it is won or lost, and the tally closes every lap.

export function boot({ jump }) {
  jump("prompt~merryo:wins 7-ringer 7-brim 7-puff 5-dont 7-peek 9-1but 8-tally~!autorun");
}

export const nohud = true;

export function meta() {
  return { title: "1buts", desc: "A set of one-button games, one after another." };
}
