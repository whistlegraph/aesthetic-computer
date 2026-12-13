import {merryFrameParam} from "../lib/merry-order.mjs";
// mo, 26.01.10
// 🎄 Mo - Shorthand for merryo with uniform timing
// URL examples:
//   /mo.1:a:b:c -> merryo 0.1-a 0.1-b 0.1-c (100ms each, loops)
//   /mo.05:tone:clock -> merryo 0.05-tone 0.05-clock (50ms each)
//   /mo:a:b:c -> loop a b c (tapes use their recorded lengths)
// Prompt examples:
//   mo.1 a b c -> same as merryo 0.1-a 0.1-b 0.1-c (handled in prompt.mjs)

export function boot({ colon, params, jump }) {
  // Parse timing from first param if it starts with "." (fractional seconds)
  // or is an integer (whole seconds).
  // URL routing converts /mo.1:a:b:c to /mo~.1:a:b:c
  // parse.mjs also converts /mo1~a~b~c to /mo~1~a~b~c
  const [first, ...timedColon] = (params?.[0] || "").split(":");
  const timing = first === "*" || /^(?:\d+|\.\d+)\*?$/.test(first) ? first : null;
  const options = [], pieces = [];
  for (const part of [...(colon || []), ...(timing ? timedColon : [])]) {
    if (/^(?:fade(?:\.\d+)?|bpm\d+(?:\.\d+)?)$/.test(part) || part === "free" || merryFrameParam.test(part)) options.push(part);
    else if (part) pieces.push(part);
  }
  pieces.push(...(timing ? params.slice(1) : params || []));
  if (pieces.length === 0) {
    jump("prompt~merryo");
    return;
  }

  const command = timing === "*" ? "mo*" : timing && Number(timing.replace(/\*$/, "")) > 0 ? "mo" + timing : "mo";
  jump("prompt~" + [command, ...options].join(":") + " " + pieces.join(" ") + "~!autorun");
}

export const nohud = true;

export function meta() {
  return {
    title: "Mo",
    desc: "🎄 Loop tapes at their own length or set a cut interval",
  };
}
