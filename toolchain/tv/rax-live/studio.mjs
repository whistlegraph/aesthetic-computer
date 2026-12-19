// Only the explicit GPU studio command accepts a manual cutoff. Numeric
// durations, including the ordinary remote camera, retain their own bounds.
export const untilCut = "until-cut";

// One simultaneous show has one relay directory. Never fall back to the
// default (TikTok) destination on an invalid or empty studio option.
export function studioSession(id) {
  if (id === undefined) return null;
  if (typeof id !== "string" || !/^[a-f0-9]{20}$/.test(id)) throw Error("Invalid studio session");
  const directory = "~/.local/state/rax-tv/studio-" + id;
  return {
    directory,
    command: "cd " + directory +
      " && exec ~/rax-live/toolchain/tv/rax-live/.venv/bin/python -B studio.py live",
  };
}

