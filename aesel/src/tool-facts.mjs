// What a finished tool call cost, in the three numbers a transcript reader
// asks for: did it fail, how long did it take, and how much did it put back
// into the model's context. The output itself stays out of the transcript.
const text = (value) => typeof value === "string" ? value
  : Array.isArray(value) ? value.map(text).join("")
  : value && typeof value === "object" ? text(value.text ?? value.content ?? value.output ?? "")
  : "";

export function toolFacts(item = {}, startedAt = null, now = Date.now()) {
  const facts = {};
  if (Number.isFinite(item.exitCode)) facts.exitCode = item.exitCode;
  const took = Number.isFinite(item.durationMs) ? item.durationMs
    : Number.isFinite(startedAt) ? Math.max(0, now - startedAt) : null;
  if (took !== null) facts.durationMs = Math.round(took);
  const output = text(item.aggregatedOutput ?? item.output ?? item.result ?? "");
  if (output) facts.outputBytes = Buffer.byteLength(output);
  return facts;
}
