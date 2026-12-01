// Synthtape
// Scratch a synthesized tape loop.
export function boot({ params, jump }) {
  jump(["video", "scrub", ...params].join("~"));
}
