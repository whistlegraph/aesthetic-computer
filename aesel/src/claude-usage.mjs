// The CLI can restore total_cost_usd and modelUsage on --resume. result.usage
// covers one turn. Streamed messages are per response and can arrive twice.
import {randomUUID} from "node:crypto";
import {inputSize, sumUsage, tokenBuckets, usageCounts, usageReceipt} from "./usage-receipt.mjs";

const known = value => Number.isFinite(value) && value >= 0;
const amount = row => row.totalTokens !== null || row.costUSD !== null;
const fields = [...tokenBuckets, "reasoningTokens", "costUSD"];

// A missing sample leaves a gap. Do not assign it to the next turn.
export function counterDelta(current, previous = 0) {
  return known(current) && known(previous) && current >= previous ? current - previous : null;
}

function difference(now, prior, remainder = false) {
  const delta = {};
  for (const key of fields) {
    delta[key] = counterDelta(now[key], prior ? prior[key] ?? (remainder ? 0 : null) : 0);
  }
  return usageCounts(delta);
}

const canonical = name => String(name || "").replace(/^anthropic\//, "").replace(/\[1m\]$/i, "");
const sameTokens = (a, b) => known(a.totalTokens) && known(b.totalTokens) &&
  a.totalTokens === b.totalTokens && tokenBuckets.every(key => (a[key] || 0) === (b[key] || 0));
const sameUSD = (a,b) => known(a) && known(b) && Math.abs(a-b)<1e-7;

function turnUsage(counts) {
  return {
    inputTokens:counts.input, outputTokens:counts.output,
    cacheReadInputTokens:counts.cacheRead, cacheCreationInputTokens:counts.cacheWrite,
    ...(known(counts.reasoningTokens) && {reasoningOutputTokens:counts.reasoningTokens}),
    ...(known(counts.costUSD) && {costUSD:counts.costUSD}),
  };
}

export class ClaudeUsage {
  #models = new Map();
  #usd = 0;
  #responses = new Map();
  #gap = false;
  #resuming = false;

  constructor({ resumeThreadId, baseline } = {}) {
    if (!resumeThreadId) return;
    this.#resuming = true;
    const prior = baseline?.threadId === resumeThreadId ? baseline : null;
    this.#usd = known(prior?.costUSD) ? prior.costUSD : null;
    for (const [name, counts] of Object.entries(prior?.models || {})) {
      this.#models.set(canonical(name), usageCounts(counts));
    }
  }

  // A private numeric watermark only. No response content or request IDs.
  baseline() {
    if (this.turnId || !this.threadId) return null;
    return {threadId:this.threadId, costUSD:this.#usd, models:Object.fromEntries(this.#models)};
  }

  start(threadId, turnId) {
    this.threadId = threadId;
    this.turnId = turnId;
    this.#responses.clear();
  }

  observe(id, model, usage) {
    if (!id || !usage || !this.turnId) return;
    const counts = usageCounts(usage);
    if (!amount(counts)) return;
    const prior = this.#responses.get(id);
    // An assistant block and a stream delta can carry different subsets.
    for (const key of fields) {
      const old = prior?.counts[key];
      if (known(old) && (!known(counts[key]) || old > counts[key])) counts[key] = old;
    }
    counts.totalTokens = Math.max(counts.totalTokens || 0, prior?.counts.totalTokens || 0,
      tokenBuckets.reduce((n,key) => n + (counts[key] || 0), 0));
    model ||= prior?.model;
    if (prior && prior.model === model && fields.every(k => prior.counts[k] === counts[k]) &&
        prior.counts.totalTokens === counts.totalTokens) return;
    this.#responses.set(id, {model, counts, observedAt:prior?.observedAt || Date.now()});
  }

  checkpoint(id, fallback, complete = true) {
    const item = this.#responses.get(id);
    if (!item || item.saved) return;
    item.saved = true;
    item.complete = complete;
    const receipt = usageReceipt({provider:"anthropic", model:item.model || fallback,
      threadId:this.threadId, turnId:this.turnId, providerResponseId:id, complete}, item.counts);
    return {...receipt, observedAt:item.observedAt};
  }

  pending(fallback, complete) {
    const rows = [];
    for (const id of this.#responses.keys()) {
      const row = this.checkpoint(id, fallback, complete);
      if (row) rows.push(row);
    }
    return rows;
  }

  finish(result, fallback) {
    const models = Object.entries(result.modelUsage || {});
    const aliases = new Map(), running = new Map();
    for (const [key, raw] of models) {
      const id = canonical(raw?.canonicalModel || key);
      aliases.set(canonical(key), id);
      const prior = running.get(id);
      running.set(id, prior ? sumUsage([prior,raw]) : usageCounts(raw));
    }
    if (models.length === 1) fallback = models[0][0];
    const receipts = this.pending(fallback, !result.is_error && !String(result.terminal_reason).startsWith("aborted"));
    const byModel = new Map();
    let lastInput = null;
    for (const response of this.#responses.values()) {
      const label = canonical(response.model || fallback);
      const model = aliases.get(label) || label;
      if (!byModel.has(model)) byModel.set(model, []);
      byModel.get(model).push(response.counts);
      if (response.complete) lastInput = inputSize(response.counts) ?? lastInput;
    }
    const summaries = new Map();
    let scope = this.#gap ? "gap" : "running";
    if (!this.#gap) for (const [model, now] of running) {
      summaries.set(model, difference(now, this.#models.get(model)));
    }
    const reported = usageCounts(result.usage);
    const visible = sumUsage([...byModel.values()].flat());
    if (this.#resuming) {
      // A stale cache (or activity outside Aesel) must not move old work
      // into this turn. A reset is proven only by matching current usage.
      const current = known(reported.totalTokens) ? reported : visible;
      const snapshot=sumUsage(running.values());
      const reset=current.totalTokens>0 && sameTokens(snapshot,current);
      const continued=this.#models.size>0 && sameTokens(sumUsage(summaries.values()),current);
      // When only a new fallback model appears, both interpretations can
      // fit the tokens. Verify the USD counter separately in that case.
      if (reset && (!continued || sameUSD(snapshot.costUSD,result.total_cost_usd))) {
        scope = "reset";
        this.#usd = known(snapshot.costUSD) && !sameUSD(snapshot.costUSD,result.total_cost_usd) ? null : 0;
        for (const [model, counts] of running) summaries.set(model, counts);
      } else if (continued && (!reset || sameUSD(snapshot.costUSD,counterDelta(result.total_cost_usd,this.#usd)))) {
        scope = "continued";
      } else {
        scope = "unknown";
        summaries.clear();
        this.#usd = null;
      }
      this.#resuming = false;
    }
    // A fallback response may report only its own running counter. Keep
    // other models' watermarks until an actual gap or session reset.
    if (this.#gap || scope === "reset" || scope === "unknown" || !running.size) this.#models.clear();
    for (const [id,counts] of running) this.#models.set(id,counts);
    // The per-turn report is useful even when the running baseline is
    // uncertain. Reconcile it only once, never once for each fallback model.
    if (!summaries.size && amount(reported)) {
      if (byModel.size <= 1) summaries.set(byModel.keys().next().value || fallback, reported);
      else if (reported.totalTokens > visible.totalTokens) {
        summaries.set(null, difference(reported, visible, true));
      }
    }
    this.#gap = !models.length;
    const perModel = [];
    const round = result.uuid || randomUUID();
    for (const model of new Set([...byModel.keys(), ...summaries.keys()])) {
      const messages = byModel.get(model) || [];
      const summary = summaries.get(model);
      const observed = sumUsage(messages);
      // The CLI can charge for auxiliary responses (e.g. compaction) that
      // never appeared on stdout. Keep only the uncovered counters.
      if (summary && amount(summary)) {
        const extra = messages.length ? difference(summary, observed, true) : summary;
        if (messages.length) extra.costUSD = null;
        if (extra.totalTokens > 0 || (!messages.length && extra.costUSD > 0)) {
          receipts.push({...usageReceipt({provider:"anthropic", model, threadId:this.threadId,
            turnId:this.turnId, roundId:round + ":" + model}, extra),
            scope:messages.length ? "turn-remainder" : "turn-model"});
          messages.push(extra);
        }
      }
      if (!messages.length) continue;
      const counts = sumUsage(messages);
      counts.costUSD = summary?.costUSD ?? counts.costUSD;
      if (known(summary?.reasoningTokens) && summary.reasoningTokens<=counts.output) {
        counts.reasoningTokens=Math.max(counts.reasoningTokens || 0,summary.reasoningTokens);
      }
      perModel.push({model, counts});
    }
    let costUSD = counterDelta(result.total_cost_usd, this.#usd);
    this.#usd = known(result.total_cost_usd) ? result.total_cost_usd : null;
    if (perModel.length === 1 && costUSD !== null) perModel[0].counts.costUSD = costUSD;
    let measured = sumUsage(perModel.map(row => row.counts));
    if (reported.totalTokens > measured.totalTokens) {
      // The CLI may include a compaction in result.usage only. No model
      // attribution is available for that portion of a multi-model turn.
      const extra = difference(reported,measured,true);
      if (extra.totalTokens>0) {
        extra.costUSD=null;
        receipts.push({...usageReceipt({provider:"anthropic",threadId:this.threadId,turnId:this.turnId,
          roundId:round+":remainder"},extra),scope:"turn-remainder"});
        perModel.push({model:null,counts:extra});
        measured=sumUsage(perModel.map(row=>row.counts));
      }
    }
    costUSD ??= measured.costUSD;
    // Some CLI versions only expose the thinking subset on result.usage.
    // Keep it at turn scope when its response or model is unknown.
    let reasoningTokens=measured.reasoningTokens;
    if (known(reported.reasoningTokens) && reported.reasoningTokens<=measured.output) {
      reasoningTokens=Math.max(reasoningTokens || 0,reported.reasoningTokens);
      if (perModel.length===1) perModel[0].counts.reasoningTokens=reasoningTokens;
    }
    const usage = perModel.map(({model, counts}) => ({model,usage:turnUsage(counts),lastInput}));
    this.turnId = null;
    return {receipts, usage, costUSD, lastInput, scope, reasoningTokens};
  }
}
