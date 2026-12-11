// Inference for Easel, on Aesthetic Computer's account.
//
// Easel drives a vendor CLI — `claude` or `codex` — which is elegant inside a
// fleet where those are installed and useless to anyone else: a stranger who
// installs Easel and holds neither subscription gets a correct interface
// attached to nothing. This endpoint is the other option. It buys the inference
// on AC's OpenRouter account and rents it to a handle, so the only thing an
// install needs is an @handle.
//
// It speaks the Anthropic Messages API, because OpenRouter serves a compatible
// endpoint and because that is the protocol Easel's existing bridge already
// understands. The client gets a stream it can parse with code it already has.
//
// What stands between this and a bill nobody meant to run up:
//
//   1. A token. No handle, no inference — there is no anonymous tier here,
//      unlike /api/ask, because this is not a demo surface. It is the engine of
//      a tool someone deliberately installed.
//   2. A model allowlist. The caller names a model and the server decides
//      whether that is one we are willing to pay for. A caller-chosen model with
//      no ceiling is the exact defect /api/ask shipped with for months.
//   3. The same daily budget /api/ask meters against, in the same collection,
//      so a handle has one allowance across everything AC buys for them rather
//      than one per endpoint.
//
// Everything is counted in braincells. A request is billed at twice the cost
// OpenRouter reports for it (easel-paid-credits.mjs), or at the model's fixed
// rate when no cost comes back. Today's free allowance is drawn first and is
// not an atomic reservation, so concurrent requests can overshoot it; once it
// is spent, each request holds its worst case from the wallet and settles the
// real charge when the stream ends.

import { stream } from "@netlify/functions";
import { randomUUID, timingSafeEqual } from "node:crypto";
import { inferenceProviderFailure } from "../../backend/easel-provider-error.mjs";
import { relayInference } from "../../backend/easel-stream.mjs";
import { requestHostedInference } from "../../backend/easel-provider.mjs";
import { ANTHROPIC_DIRECT, EASEL_MODELS as MODELS, inferenceRequest, inferenceBudgetFailure } from "../../backend/easel-policy.mjs";

// A coarse client label for the Braincell ledger: an explicit x-ac-client, or
// the first product token of the user agent. Never the full agent string.
const spendClient = (headers = {}) =>
  String(headers["x-ac-client"] || String(headers["user-agent"] || "").split(/[\s/]/)[0] || "")
    .toLowerCase().replace(/[^a-z0-9._-]/g, "").slice(0, 40);

const AUTH_TIMEOUT_MS = 3000;

function fail(statusCode, message, details = {}) {
  return {
    statusCode,
    headers: { "Content-Type": "application/json; charset=utf-8" },
    body: JSON.stringify({ error: { message, ...details } }),
  };
}

export const handler = stream(async (event) => {
  if (event.httpMethod === "OPTIONS") {
    return {
      statusCode: 200,
      headers: {
        "Access-Control-Allow-Origin": "*",
        "Access-Control-Allow-Methods": "POST, OPTIONS",
        "Access-Control-Allow-Headers": "Content-Type, Authorization",
      },
      body: "",
    };
  }
  if (event.httpMethod !== "POST") return fail(405, "POST only.");

  const key = process.env.OPENROUTER_API_KEY;

  // A turn worker (apple/whistlegraph/TURNS.md) runs turns for people who are
  // not holding their phone, so it has no user token. It presents the shared
  // worker secret and names the owner it is working for; everything after
  // this line — handle, allowance, paid hold, settlement — happens as that
  // owner, exactly as if the phone had called.
  const workerSecret = process.env.WHISTLEGRAPH_WORKER_SECRET || "";
  const presented = String(event.headers?.["x-ac-worker"] || "");
  const asWorker = workerSecret.length >= 32 && presented.length === workerSecret.length
    && timingSafeEqual(Buffer.from(presented), Buffer.from(workerSecret));
  // A worker that is turned away must hear so plainly: "Run /login" would send
  // the person holding the phone after a fault that is on the server.
  if (presented && !asWorker) {
    return fail(workerSecret.length >= 32 ? 401 : 503, workerSecret.length >= 32
      ? "The turn worker's secret does not match this server's."
      : "This server cannot accept turn workers: WHISTLEGRAPH_WORKER_SECRET is not set.");
  }
  if (!asWorker && !event.headers?.authorization) {
    return fail(401, "Easel's hosted inference needs an Aesthetic Computer handle. Run /login.");
  }

  // Who is asking, and may they?
  let handle = "", userSub = "";
  try {
    const { authorize, getHandleOrEmail } = await import("../../backend/authorization.mjs");
    if (asWorker) {
      userSub = String(event.headers?.["x-ac-owner"] || "");
      if (!userSub || userSub.length > 200) return fail(400, "The worker must name the owner it works for.");
    } else {
      const user = await Promise.race([
        authorize(event.headers),
        new Promise((_, reject) => setTimeout(() => reject(new Error("auth timeout")), AUTH_TIMEOUT_MS)),
      ]);
      if (!user?.sub) return fail(401, "That token is not valid.");
      userSub = user.sub;
    }
    const handleOrEmail = await getHandleOrEmail(userSub);
    if (typeof handleOrEmail === "string" && handleOrEmail.startsWith("@")) {
      handle = handleOrEmail.slice(1);
    }
  } catch (error) {
    // Unlike /api/ask, a failed check here refuses rather than falling back:
    // there is no cheap tier to fall back to, and serving inference to a caller
    // we could not identify is the thing this endpoint exists to prevent.
    return fail(503, `Could not verify that token: ${error.message}`);
  }
  if (!handle) {
    return fail(403, "This account has no @handle yet. Claim one at aesthetic.computer.");
  }

  let body;
  try {
    body = JSON.parse(event.body);
  } catch (error) {
    return fail(400, `Malformed request: ${error.message}`);
  }

  let model, maxTokens, reasoning, thinking;
  try { ({ model, maxTokens, reasoning, thinking } = inferenceRequest(body)); }
  catch (error) { return fail(400, error.message); }
  // A curated account runs only its curator's menu; Automatic means the
  // curator's default, or the house default for an account without a menu.
  // Workers act for their owner's product, not the menu.
  if (!asWorker) {
    let menu = null;
    try { menu = await (await import("../../backend/aesel-curation.mjs")).readCuration(userSub); }
    catch (error) { console.log("🧭 curation lookup failed —", error.message); }
    try { model = (await import("../../backend/aesel-curation.mjs")).curatedModel(menu, body.model === undefined ? undefined : model); }
    catch (error) { return fail(403, error.message); }
  }
  // Hosted Aesel always uses the AC router account. The separate turn worker
  // keeps its existing direct-Claude option.
  const credits = asWorker ? process.env.ANTHROPIC_CREDITS_KEY : undefined;
  const direct = credits && ANTHROPIC_DIRECT[model];
  if (!direct && !key) return fail(503, "Hosted inference is not configured for that model.");

  // Has this handle spent its day? Over budget is a refusal here rather than a
  // downgrade, because there is nothing cheaper to downgrade to — and a clear
  // "come back tomorrow" beats a session that mysteriously gets worse.
  let budget = null;
  try {
    const { checkBudget } = await import("../../backend/ai-budget.mjs");
    budget = await checkBudget(handle);
  } catch (error) {
    console.log("🪙 easel: budget unavailable —", error.message);
  }
  // Every handle, the owner's included, draws the free allowance and then braincells.
  const budgetFailure = inferenceBudgetFailure(budget, handle);
  let paidHold = null;
  if (budgetFailure) {
    if (budgetFailure.statusCode !== 429) return fail(budgetFailure.statusCode, budgetFailure.message);
    try {
      const {authorizePaidRequest}=await import("../../backend/easel-paid-credits.mjs");
      paidHold=await authorizePaidRequest({user:userSub,model,body,maxTokens,product:asWorker?"whistlegraph":"aesel"});
    } catch (error) {
      const details = error.requiredBraincells ? { code: "insufficient_braincells", requiredBraincells: error.requiredBraincells } : {};
      return fail(error.statusCode || 503, error.message, details);
    }
  }
  const settlePaid = async braincells => {
    if(!paidHold)return;
    const {withWallets,settleDurably}=await import("../../backend/easel-paid-credits.mjs");
    await withWallets(w=>settleDurably(paidHold,braincells,w));
  };

  const controller = new AbortController();
  const {INFERENCE_DEADLINE_MS}=await import("../../backend/easel-paid-credits.mjs");
  const deadline=setTimeout(()=>controller.abort(),INFERENCE_DEADLINE_MS);
  deadline.unref?.();
  let upstream, provider;
  try { ({ response: upstream, provider } = await requestHostedInference({
    model, maxTokens, body, reasoning, thinking, credits, key,
    signal: controller.signal,
  }));

  } catch(error) { clearTimeout(deadline); await settlePaid(0); return fail(502,"Inference provider could not be reached."); }

  console.log(`🎨 easel @${handle} — ${MODELS[model].label} (${provider})${budget ? ` · ${budget.remaining} left` : ""}`);
  if (!upstream.ok) {
    clearTimeout(deadline);
    await settlePaid(0);
    const detail = await upstream.text();
    console.log(`🎨 easel upstream ${upstream.status}: ${detail.slice(0, 200)}`);
    return fail(upstream.status, inferenceProviderFailure(upstream.status, detail));
  }

  // Pass the SSE through untouched, watching for the usage block on the way so
  // the meter records real spend. Tapping the stream rather than buffering it
  // keeps the first token as fast as the provider makes it.
  const responseId = randomUUID();
  const passthrough = relayInference(upstream.body, {
    abort: () => controller.abort(),
    onFinish: () => clearTimeout(deadline),
    onSettlementError: () => console.error("[aesel] settlement pending recovery", paidHold?.id || "free-allowance"),
    onUsage: async (tokens, usage) => {
      const { recordUsage } = await import("../../backend/ai-budget.mjs");
      const {usageBraincells,reservationSize,anthropicCost}=await import("../../backend/easel-paid-credits.mjs");
      const braincells=usageBraincells({model,tokens,cost:provider==="anthropic"?anthropicCost(model,usage):usage?.cost,
        inputBound:paidHold?.inputBound??reservationSize(body,0)});
      if(paidHold) await settlePaid(braincells);
      else await recordUsage(handle, braincells, { model });
      // Reporting only, after billing: which model, for whom, paid or free.
      const {recordSpend}=await import("../../backend/braincell-ledger.mjs");
      await recordSpend({product:asWorker?"whistlegraph":"aesel",client:spendClient(event.headers),
        handle,user:userSub,model,braincells,paid:Boolean(paidHold),usage,provider,responseId});
      return braincells;
    },
  });

  return {
    statusCode: 200,
    headers: {
      "Content-Type": "text/event-stream; charset=utf-8",
      "Cache-Control": "no-cache, no-transform",
      "X-Accel-Buffering": "no",
      "X-Aesel-Response-Id": responseId,
      "X-Aesel-Provider": provider,
      "Access-Control-Expose-Headers": "X-Aesel-Response-Id, X-Aesel-Provider",
      "Access-Control-Allow-Origin": "*",
    },
    body: passthrough,
  };
});
