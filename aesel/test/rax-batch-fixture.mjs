// Loaded after harness-tui-fixture.mjs: log each turn's text, and report a
// large context on the first turn so the next Rax tickets start a fresh thread.
import { appendFileSync } from "node:fs";
import { BACKENDS } from "../src/backends.mjs";
const log = (value) => appendFileSync(process.env.AESEL_TEST_LOG, JSON.stringify(value) + "\n");
// Every backend shares the fixture's one Engine class: wrap it once.
for (const Engine of new Set(Object.values(BACKENDS).map((backend) => backend.Engine))) {
  const start = Engine.prototype.startTurn;
  Engine.prototype.startTurn = async function (text, ...rest) {
    log({ event: "turn", text });
    const first = this.turns === 0;
    const result = await start.call(this, text, ...rest);
    if (first) {
      const usage = { inputTokens: 90000, cachedInputTokens: 0, outputTokens: 10, reasoningOutputTokens: 0, totalTokens: 90010 };
      this.emit("notification", { method: "thread/tokenUsage/updated", params: { threadId: this.threadId, turnId: "fixture-turn", tokenUsage: { total: usage, last: usage } } });
    }
    return result;
  };
}
