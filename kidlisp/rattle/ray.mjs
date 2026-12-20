// Exercise the existing renderer without a process launch per intersection.
// Record a frame, run every kernel call in one batch, then replay the frame
// using only the executable's answers, checking the call sequence as we go.
import { readFileSync } from "node:fs";
import { RAY_BINDINGS, rayKernel, renderRayFrame } from "../benchmarks/raytrace.mjs";
import { paintingPNG } from "../../system/public/aesthetic.computer/lib/painting-png.mjs";
import { compare } from "./check.mjs";
import { compileRattle, parseExpression } from "./compile.mjs";
import { buildRattle, encodeRequest, runRattle } from "./native.mjs";

export function prepareRay(controls = {}) {
  const text = readFileSync(new URL("../benchmarks/ray-sphere.lisp", import.meta.url), "utf8");
  const { source, rows: [literals] } = compileRattle([parseExpression(text)], { bindings: RAY_BINDINGS });
  const kernels = ["reference", "plan", "wasm"].map(name => rayKernel(text, name));
  const request = values => encodeRequest(0, [...values, ...literals]);
  const requests = [], expected = [];
  const reference = renderRayFrame({
    beginFrame: frame => kernels.forEach(kernel => kernel.beginFrame(frame)),
    evaluate(values) {
      const [answer, plan, wasm] = kernels.map(kernel => kernel.evaluate(values));
      if (!Object.is(answer, plan) || !Object.is(answer, wasm)) throw new Error("Ray kernel disagreement");
      requests.push(request(values));
      expected.push(answer);
      return answer;
    },
  }, controls);

  function replay(results) {
    compare({ requests, expected }, results);
    let i = 0;
    const frame = renderRayFrame({
      beginFrame() {},
      evaluate(values) {
        if (!requests[i]?.equals(request(values))) throw new Error(`Ray inputs diverged at ${i}`);
        return results[i++];
      },
    }, controls);
    if (i !== requests.length || !Buffer.from(frame.rgba).equals(Buffer.from(reference.rgba))) {
      throw new Error("Rattle ray frame diverged");
    }
    return frame;
  }
  return { source, requests, expected, replay };
}

function terminal({ width, height, rgba }) {
  const rgb = i => `${rgba[i]};${rgba[i + 1]};${rgba[i + 2]}`;
  let output = "";
  for (let y = 0; y < height; y += 2) {
    for (let x = 0; x < width; x++) {
      const i = 4 * (y * width + x);
      output += `\x1b[38;2;${rgb(i)};48;2;${rgb(i + 4 * width)}m▀`;
    }
    output += "\x1b[0m\n";
  }
  return output;
}

export async function runRay(png) {
  const batch = prepareRay(png ? {} : { width: 64, height: 36 });
  const { binary } = buildRattle(batch.source);
  const frame = batch.replay(runRattle(binary, batch.requests));
  const { width, height, rgba, intersections } = frame;
  if (png) {
    const blob = await paintingPNG({ width, height, pixels: rgba });
    process.stdout.write(Buffer.from(await blob.arrayBuffer()));
  } else {
    process.stdout.write(terminal(frame));
  }
  console.error(`${intersections} matching ray/sphere tests, ${width}×${height} identical pixels.`);
}
