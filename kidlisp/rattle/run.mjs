#!/usr/bin/env node
import { compare, examples, prepare, show } from "./check.mjs";
import { compileRattle, parseExpression } from "./compile.mjs";
import { buildRattle, runRattle } from "./native.mjs";

const usage = `node kidlisp/rattle/run.mjs '(/ 10 0 2)'
node kidlisp/rattle/run.mjs --source '(/ 10 0 2)'
node kidlisp/rattle/run.mjs --check
node kidlisp/rattle/run.mjs --ray
node kidlisp/rattle/run.mjs --ray --png > ray.png
node kidlisp/rattle/run.mjs --roz < tables.bin > fused.bin`;

async function main(args) {
  if (!args.length || args[0] === "--help") {
    console.log(usage);
    return;
  }
  if (args.length === 2 && args[0] === "--source") {
    process.stdout.write(compileRattle([parseExpression(args[1])]).source);
    return;
  }
  if (args[0] === "--ray" && (args.length === 1 || (args.length === 2 && args[1] === "--png"))) {
    const { runRay } = await import("./ray.mjs");
    return runRay(args[1] === "--png");
  }
  if (args.length !== 1) throw new Error(usage);
  if (args[0] === "--roz") {
    const { filter } = await import("./roz/filter.mjs");
    return filter();
  }
  const sweep = args[0] === "--check";
  const sources = sweep ? examples : args;
  const batch = prepare(sources, sweep);
  const { binary, digest } = buildRattle(batch.source);
  const answers = runRattle(binary, batch.requests);
  compare(batch, answers);
  if (sweep) {
    console.log(`${answers.length} results agree across KidLisp, numeric-v1, Wasm and Rattle.`);
    console.log("Verified executable SHA-256 " + digest);
    buildRattle(batch.source, { mutate: true });
    console.log("Rattle rejected the changed division rule.");
  } else {
    console.log(show(answers[0]));
  }
}

try {
  await main(process.argv.slice(2));
} catch (error) {
  console.error(error.message);
  process.exitCode = 1;
}
