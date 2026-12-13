import { sliceScore } from "./synth-slices.mjs";

export function synthSpec(rest) {
    const style =
      rest.includes("break") || rest.includes("beat")
        ? "break"
        : rest.includes("house")
          ? "house"
          : rest.includes("dub")
            ? "dub"
            : rest.includes("sine") || rest.includes("line")
              ? "sine"
              : rest.includes("kick")
                ? "kick"
                : rest.includes("hat") || rest.includes("hats")
                  ? "hat"
                  : rest.includes("snare")
                    ? "snare"
                    : rest.includes("acid")
                      ? "acid"
                      : rest.includes("arp")
                        ? "arp"
                        : rest.includes("bell") || rest.includes("bells")
                          ? "bell"
                          : "bed";
    const cue = rest.find((word) => ["pip", "tok", "ting"].includes(word) || Object.hasOwn(sliceScore, word));
    const nums = rest.map(parseFloat).filter((n) => Number.isFinite(n));
    const score = sliceScore[cue];
    const barSeconds = 16 / (score?.stepRate || 8);
    let duration = nums[0] || (score?.bars ?? 4) * barSeconds;
    if (rest.includes("bar")) duration = barSeconds;
    const fps = nums[1] || 30;
    return { duration: Math.max(1, Math.min(30, duration)), fps, style: cue || style };
}
