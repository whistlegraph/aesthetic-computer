// The transcript and libaesel use disjoint token buckets. Anthropic reports
// fresh input; OpenAI/Codex include cache hits in the reported input total.
const numeric = value => Number.isFinite(value) && value >= 0 ? value : null;

export function usageCounts(usage, { inclusiveInput } = {}) {
  usage ??= {};
  inclusiveInput ??= usage.prompt_tokens != null || usage.input_tokens_details?.cached_tokens != null
    || usage.cached_input_tokens != null || usage.cachedInputTokens != null;
  const input = numeric(usage.input_tokens ?? usage.inputTokens ?? usage.prompt_tokens ?? usage.input);
  const cacheRead = numeric(usage.cache_read_input_tokens ?? usage.cacheReadInputTokens ??
    usage.cached_input_tokens ?? usage.cachedInputTokens ?? usage.input_tokens_details?.cached_tokens ??
    usage.prompt_tokens_details?.cached_tokens ?? usage.cacheRead);
  const cacheWrite = numeric(usage.cache_creation_input_tokens ?? usage.cacheCreationInputTokens ??
    usage.cache_write_input_tokens ?? usage.cacheWriteInputTokens ?? usage.prompt_tokens_details?.cache_write_tokens ?? usage.cacheWrite);
  const fresh = inclusiveInput && input !== null ? Math.max(0, input - (cacheRead || 0) - (cacheWrite || 0)) : input;
  const output = numeric(usage.output_tokens ?? usage.outputTokens ?? usage.completion_tokens ?? usage.output);
  // Reasoning (including Claude's thinking) is a subset of generated tokens.
  const reasoning = numeric(usage.reasoning_output_tokens ?? usage.reasoningOutputTokens ??
    usage.output_tokens_details?.thinking_tokens ?? usage.output_tokens_details?.reasoning_tokens ??
    usage.completion_tokens_details?.reasoning_tokens ?? usage.thinkingTokens ?? usage.reasoningTokens);
  const total = numeric(usage.total_tokens ?? usage.totalTokens);
  const known = [fresh, output, cacheRead, cacheWrite].filter(value => value !== null);
  return {
    input: fresh, output, cacheRead, cacheWrite,
    ...(reasoning !== null && {reasoningTokens: reasoning}),
    totalTokens: total ?? (known.length ? known.reduce((sum, value) => sum + value, 0) : null),
    costUSD: numeric(usage.cost ?? usage.costUSD),
  };
}

export const tokenBuckets = ["input", "cacheRead", "cacheWrite", "output"];

export function inputSize(counts) {
  if (!Number.isFinite(counts.input)) return null;
  return counts.input + (counts.cacheRead || 0) + (counts.cacheWrite || 0);
}

// An auxiliary total or a delta spanning several requests is not a context
// size. Codex supplies a separate last-request reading with its watermark.
export function responseInput(receipt) {
  if (!receipt.complete || receipt.scope === "turn-remainder" || receipt.scope === "turn-model") return null;
  if (receipt.provider === "codex") return numeric(receipt.lastInput);
  return inputSize(receipt);
}

export function usageKey(receipt) {
  const id = receipt.providerResponseId || receipt.responseId || receipt.roundId;
  return id ? JSON.stringify([receipt.provider, id]) : null;
}

// Keep unknown counters distinct from measured zero. Costs only add up when
// every row is priced. A missing quote must never turn into a free response.
export function sumUsage(rows) {
  const result = {};
  let priced = 0, count = 0;
  for (const raw of rows) {
    const row = usageCounts(raw);
    count++;
    for (const field of [...tokenBuckets, "reasoningTokens", "totalTokens", "costUSD"]) {
      if (numeric(row[field]) === null) continue;
      result[field] = (result[field] ?? 0) + row[field];
      if (field === "costUSD") priced++;
    }
  }
  if (priced !== count) result.costUSD = null;
  return usageCounts(result);
}

export function usageReceipt({provider, model, threadId, turnId, responseId, providerResponseId,
  roundId = providerResponseId || responseId, complete = true}, counts) {
  return { provider, model: model || null, threadId: threadId || null, turnId: turnId || null,
    responseId: responseId || providerResponseId || null, providerResponseId: providerResponseId || null,
    roundId, complete, ...counts };
}
