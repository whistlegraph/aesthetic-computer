// The transcript and libaesel use disjoint token buckets. Anthropic reports
// fresh input; OpenAI/Codex include cache hits in the reported input total.
const numeric = value => Number.isFinite(value) && value >= 0 ? value : null;

export function usageCounts(usage, { inclusiveInput } = {}) {
  usage ??= {};
  inclusiveInput ??= usage.prompt_tokens != null || usage.input_tokens_details?.cached_tokens != null
    || usage.cached_input_tokens != null || usage.cachedInputTokens != null;
  const input = numeric(usage.input_tokens ?? usage.inputTokens ?? usage.prompt_tokens);
  const cacheRead = numeric(usage.cache_read_input_tokens ?? usage.cacheReadInputTokens ??
    usage.cached_input_tokens ?? usage.cachedInputTokens ?? usage.input_tokens_details?.cached_tokens ??
    usage.prompt_tokens_details?.cached_tokens);
  const cacheWrite = numeric(usage.cache_creation_input_tokens ?? usage.cacheCreationInputTokens ??
    usage.cache_write_input_tokens ?? usage.cacheWriteInputTokens);
  const fresh = inclusiveInput && input !== null ? Math.max(0, input - (cacheRead || 0) - (cacheWrite || 0)) : input;
  const output = numeric(usage.output_tokens ?? usage.outputTokens ?? usage.completion_tokens);
  const total = numeric(usage.total_tokens ?? usage.totalTokens);
  const known = [fresh, output, cacheRead, cacheWrite].filter(value => value !== null);
  return {
    input: fresh, output, cacheRead, cacheWrite,
    totalTokens: total ?? (known.length ? known.reduce((sum, value) => sum + value, 0) : null),
    costUSD: numeric(usage.cost ?? usage.costUSD),
  };
}

export function usageReceipt({provider, model, threadId, turnId, responseId, providerResponseId,
  roundId = providerResponseId || responseId, complete = true}, counts) {
  return { provider, model: model || null, threadId: threadId || null, turnId: turnId || null,
    responseId: responseId || providerResponseId || null, providerResponseId: providerResponseId || null,
    roundId, complete, ...counts };
}
