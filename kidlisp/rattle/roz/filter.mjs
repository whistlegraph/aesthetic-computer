import { buildRoz, executeBinary } from "../native.mjs";
import { checkTables, requestSize, responseSize } from "./tables.mjs";

export async function filter() {
  const input = Buffer.alloc(requestSize);
  let offset = 0;
  for await (const chunk of process.stdin) {
    if (offset + chunk.length > input.length) throw new Error("Extra lookup data");
    offset += chunk.copy(input, offset);
  }
  if (offset !== input.length) throw new Error("Expected five complete 128 by 128 lookup tables");
  const { binary, digest } = buildRoz();
  const output = executeBinary(binary, input, responseSize);
  checkTables(input, output);
  console.error("Verified $roz executable SHA-256 " + digest);
  process.stdout.write(output);
}
