// 1buts, 26.12.28
// A set of one-button games, one after another, round and round, with one
// tune under all of them. Each ends when it is won or lost and the next
// starts on the beat; the tally closes every lap.

export function boot({ jump }) {
  jump("prompt~merryo:wins:tune 8-ringer 8-brim 8-puff 6-dont 8-peek 8-leap 4-tally~!autorun");
}

export const nohud = true;

export function meta() {
  return { title: "1buts", desc: "A set of one-button games, one after another, on one tune." };
}
