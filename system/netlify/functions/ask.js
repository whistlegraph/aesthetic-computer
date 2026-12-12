const { stream } = require("@netlify/functions");

const dev = process.env.CONTEXT === "dev";

// The model a caller may reach without signing in. Anonymous traffic still
// works — the front page has to demo itself to someone who has never logged in
// — but it demos itself on the cheap tier. The expensive models are the thing a
// handle buys, because `hint` is caller-supplied and was, until now, the only
// thing deciding how much a stranger could spend of ours.
// 🏠 A model on this machine. In dev, setting ASK_LOCAL_URL to an
// OpenAI-compatible base (Ollama: http://127.0.0.1:11434/v1) sends every ask
// there instead of to a paid provider, whatever the hint says — so `make` and
// friends run offline with no client change. Dev only: production ignores it.
const LOCAL_URL = dev ? (process.env.ASK_LOCAL_URL || "").replace(/\/+$/, "") : "";
const LOCAL_MODEL = process.env.ASK_LOCAL_MODEL || "qwen2.5-coder:7b";
// A local model that has gone idle is reloaded from disk before it answers.
const LOCAL_TIMEOUT_MS = 120000;

const ANONYMOUS_MODEL = "gpt-4o-mini";
const ANONYMOUS_MAX_TOKENS = 512;
const AUTH_TIMEOUT_MS = 3000;

const allowedOrigins = [
  "https://aesthetic.computer",
  "https://botce.ac",
  "https://chat-system.aesthetic.computer",
];

// Supports both OpenAI and Anthropic Claude models
// 
// Model detection: Any model name containing "claude" routes to Anthropic API
//
// CLAUDE 4.5 MODELS (Anthropic) - Current as of Jan 2026:
// - claude-haiku-4-5-20251001 (Fastest, $1/MTok input, $5/MTok output) ⭐ RECOMMENDED for simple tasks
// - claude-sonnet-4-5-20250929 (Best balance, $3/MTok input, $15/MTok output)
// - claude-opus-4-5-20251101 (Most intelligent, $5/MTok input, $25/MTok output)
//
// LEGACY CLAUDE MODELS (may be deprecated):
// - claude-sonnet-4-20250514, claude-opus-4-20250514
// - claude-3-5-sonnet-20241022, claude-3-5-haiku-20241022
//
// OPENAI MODELS:
// - gpt-4o (Default for code hints)
// - gpt-4o-mini (Default model)
// - gpt-3.5-turbo
//
// USAGE EXAMPLES:
// "code:claude-haiku-4-5-20251001" - Fast code generation with Haiku 4.5
// "code:claude-sonnet-4-5-20250929" - High quality code with Sonnet 4.5
// "character:gpt-4o-mini" - Character interactions with OpenAI
//
// ENVIRONMENT VARIABLES REQUIRED:
// - ANTHROPIC_CREDITS_KEY or ANTHROPIC_API_KEY (for Claude models; the
//   credits key, AC's claimed API credits, is spent first when set)
// - OPENAI_API_KEY (for OpenAI models)

async function handleClaudeRequest(messages, model, temperature, top_p, max_tokens, origin, handle = "") {
  const anthropicKey = process.env.ANTHROPIC_CREDITS_KEY || process.env.ANTHROPIC_API_KEY;
  if (!anthropicKey) {
    console.error("ANTHROPIC_API_KEY not configured");
    return {
      statusCode: 500,
      headers: { "Content-Type": "text/plain" },
      body: "Claude API not configured",
    };
  }

  // Extract system messages for Anthropic API format
  const systemMessages = messages.filter(msg => msg.role === "system");
  const nonSystemMessages = messages.filter(msg => msg.role !== "system");
  
  // Combine system messages into a single system parameter
  const systemContent = systemMessages.map(msg => msg.content).join("\n\n");
  
  const payload = {
    model,
    messages: nonSystemMessages,
    temperature,
    top_p,
    max_tokens,
    stream: true,
  };

  // Add system parameter if we have system content
  if (systemContent) {
    payload.system = systemContent;
  }

  // Add timeout and connection error handling
  const controller = new AbortController();
  const timeoutId = setTimeout(() => controller.abort(), 30000); // 30 second timeout
  
  let res;
  try {
    res = await fetch("https://api.anthropic.com/v1/messages", {
      method: "POST",
      headers: {
        "Content-Type": "application/json",
        "x-api-key": anthropicKey,
        "anthropic-version": "2023-06-01",
      },
      body: JSON.stringify(payload),
      signal: controller.signal,
    });
    clearTimeout(timeoutId);
  } catch (error) {
    clearTimeout(timeoutId);
    console.error("Anthropic fetch error:", error);
    
    // Handle specific error types
    if (error.name === 'AbortError') {
      return {
        statusCode: 408,
        headers: { "Content-Type": "text/plain" },
        body: "Request timeout",
      };
    }
    
    if (error.code === 'ECONNRESET' || error.message.includes('ECONNRESET')) {
      return {
        statusCode: 503,
        headers: { "Content-Type": "text/plain" },
        body: "Connection reset by server",
      };
    }
    
    return {
      statusCode: 500,
      headers: { "Content-Type": "text/plain" },
      body: "Network error",
    };
  }

  if (!res.ok) {
    const errorData = await res.json().catch(() => ({ error: "Failed to parse error response" }));
    console.error("Anthropic request failed:", JSON.stringify(errorData, null, 2));
    return {
      statusCode: 500,
      headers: { "Content-Type": "text/plain" },
      body: "Error",
    };
  }

  const stream = new ReadableStream({
    async start(controller) {
      let buffer = "";
      let tokenUsage = null;

      try {
        const reader = res.body.getReader();
        
        while (true) {
          let result;
          try {
            result = await reader.read();
          } catch (readError) {
            console.error("Stream read error:", readError);
            if (readError.code === 'ECONNRESET' || readError.message.includes('ECONNRESET')) {
              controller.enqueue(new TextEncoder().encode("\n\n[Connection lost - partial response]"));
            }
            break;
          }
          
          if (result.done) break;
          
          const chunkText = new TextDecoder().decode(result.value);
          buffer += chunkText;

          // Process complete SSE events (separated by double newlines)
          let boundary = buffer.indexOf("\n\n");
          while (boundary !== -1) {
            const sseEvent = buffer.slice(0, boundary).trim();
            buffer = buffer.slice(boundary + 2);
            boundary = buffer.indexOf("\n\n");

            if (sseEvent) {
              // Parse SSE event (can have multiple lines: event: type, data: json)
              const lines = sseEvent.split('\n');
              let eventType = '';
              let eventData = '';
              
              for (const line of lines) {
                if (line.startsWith('event: ')) {
                  eventType = line.slice(7).trim();
                } else if (line.startsWith('data: ')) {
                  eventData = line.slice(6).trim();
                }
              }
              
              if (eventData) {
                try {
                  const json = JSON.parse(eventData);
                  
                  // Handle different Anthropic event types
                  if (json.type === "content_block_delta" && json.delta?.type === "text_delta") {
                    const text = json.delta.text || "";
                    if (text) {
                      controller.enqueue(new TextEncoder().encode(text));
                    }
                  } else if (json.type === "message_stop") {
                    // Log token usage before closing
                    if (tokenUsage) {
                      const inputTokens = tokenUsage.input_tokens || 0;
                      const outputTokens = tokenUsage.output_tokens || 0;
                      const totalTokens = inputTokens + outputTokens;
                      const maxTokens = max_tokens;
                      // 🪙 Bill the handle what this actually cost. Fire and
                      // forget: the answer is already delivered and an
                      // accounting write must never delay or fail it.
                      if (handle) {
                        import("../../backend/ai-budget.mjs")
                          .then(({ recordUsage }) => recordUsage(handle, totalTokens, { model }))
                          .catch(() => {});
                      }
                      
                      // Create visual progress bar for output tokens vs limit
                      const outputProgress = Math.min(outputTokens / maxTokens, 1.0);
                      const barLength = 20;
                      const filledBars = Math.floor(outputProgress * barLength);
                      
                      // Terminal escape codes for colors
                      const colors = {
                        green: '\x1b[32m',
                        orange: '\x1b[33m',
                        red: '\x1b[31m',
                        reset: '\x1b[0m'
                      };
                      
                      // Color coding: green if under 80%, orange if 80-95%, red if over 95%
                      let color = colors.green;
                      if (outputProgress > 0.95) color = colors.red;
                      else if (outputProgress > 0.8) color = colors.orange;
                      
                      const outputBar = color + '█'.repeat(filledBars) + colors.reset + colors.red + '█'.repeat(barLength - filledBars) + colors.reset;
                      const percentage = Math.round(outputProgress * 100);
                      
                      console.log(`📊 Claude Tokens: In:${inputTokens} Out:${outputTokens}/${maxTokens} ${outputBar} ${percentage}%`);
                      
                      // Check if Claude hit the maximum token limit (100% usage)
                      if (outputTokens === maxTokens) {
                        console.log(`🚨 Claude hit maximum token limit: ${outputTokens}/${maxTokens} tokens`);
                        // Send error message to client for compilation error handling
                        const errorMessage = "COMPILATION ERROR: Maximum tokens reached - response truncated";
                        controller.enqueue(new TextEncoder().encode(errorMessage));
                      }
                    }
                    controller.close();
                    return;
                  } else if (json.type === "message_start" && json.message?.usage) {
                    // Capture initial token usage (input tokens)
                    tokenUsage = json.message.usage;
                  } else if (json.type === "message_delta" && json.usage) {
                    // Update token usage with output tokens
                    tokenUsage = { ...tokenUsage, ...json.usage };
                  }
                  // Skip other event types (ping, content_block_start, etc.)
                } catch (e) {
                  console.error("Error parsing Anthropic response:", e);
                  // Don't error the whole stream for one bad event
                }
              }
            }
          }
        }
        
        controller.close();
      } catch (e) {
        console.error("Stream error:", e);
        
        // Try to send a helpful error message to the client
        try {
          if (e.code === 'ECONNRESET' || e.message.includes('ECONNRESET')) {
            controller.enqueue(new TextEncoder().encode("\n\n[Connection reset - response may be incomplete]"));
          } else {
            controller.enqueue(new TextEncoder().encode("\n\n[Stream error occurred]"));
          }
        } catch (controllerError) {
          console.error("Error enqueueing error message:", controllerError);
        }
        
        // Close the stream gracefully instead of erroring
        try {
          controller.close();
        } catch (closeError) {
          console.error("Error closing controller:", closeError);
          controller.error(e);
        }
      }
    },
  });

  return {
    headers: {
      "Content-Type": "text/event-stream",
      "Access-Control-Allow-Origin": origin,
    },
    statusCode: 200,
    body: stream,
  };
}

exports.handler = stream(async (event) => {
  const origin = event.headers.origin;

  // CORS handling
  if (!dev && !allowedOrigins.includes(origin)) {
    return {
      statusCode: 403,
      headers: { "Content-Type": "text/plain" },
      body: "Access denied.",
    };
  }

  // Handle OPTIONS preflight requests
  if (event.httpMethod === "OPTIONS") {
    return {
      statusCode: 200,
      headers: {
        "Content-Type": "text/plain",
        "Access-Control-Allow-Origin": origin,
        "Access-Control-Allow-Methods": "POST, OPTIONS",
        "Access-Control-Allow-Headers": "Content-Type, Authorization",
      },
      body: "Success!",
    };
  }

  if (event.httpMethod !== "POST") {
    return {
      statusCode: 405,
      headers: { "Content-Type": "text/plain" },
      body: "Wrong method.",
    };
  }

  let body;
  try {
    body = JSON.parse(event.body || "{}");
  } catch {
    return {
      statusCode: 400,
      headers: { "Content-Type": "text/plain", "Access-Control-Allow-Origin": origin },
      body: "Invalid JSON.",
    };
  }
  const { messages: inputMessages, hint = "" } = body || {};
  if (!Array.isArray(inputMessages) || inputMessages.length === 0 ||
      typeof hint !== "string" || inputMessages.some((message) =>
        !message || !["system", "user", "assistant"].includes(message.by) ||
        typeof message.text !== "string")) {
    return {
      statusCode: 400,
      headers: { "Content-Type": "text/plain", "Access-Control-Allow-Origin": origin },
      body: "Expected a nonempty messages array with valid roles and text, and a string hint.",
    };
  }

  try {
    const messages = inputMessages.map((message) => {
      return { role: message.by, content: message.text };
    });

    // Defaults
    let temperature = 1;
    let top_p = 1;
    let max_tokens = 256;

    if (hint.startsWith("character")) {
      temperature = 1;
      top_p = 0.5;
      max_tokens = 256;
    }

    // Parse model from hint - handle both "model" and "prefix:model" formats
    let model;
    if (hint.includes(":")) {
      model = hint.split(":")[1] || "gpt-4o-mini";
    } else if (hint.includes("claude") || hint.includes("gpt") || hint.includes("o1")) {
      // Direct model name without prefix
      model = hint;
    } else {
      model = "gpt-4o-mini";
    }

    if (hint.startsWith("code")) {
      // Only set default model if none was specified in the hint
      const hasModelInHint = hint.includes(":") && hint.split(":")[1] !== "";
      console.log("🔧 Code hint detected, hasModelInHint:", hasModelInHint);
      if (!hasModelInHint) {
        model = "gpt-4o";
        console.log("🔧 No model specified, using default:", model);
      } else {
        console.log("🔧 Using model from hint:", model);
      }
      max_tokens = 4096; // Increased for longer, more detailed code responses (was 512)
      temperature = 1;
      console.log("♦ Using tokens:", max_tokens);
      console.log("🌡 Temperature:", temperature);
    }
    
    if (LOCAL_URL) model = LOCAL_MODEL;
    console.log("🔧 Final model from hint:", model);

    // 🔑 Who is asking. The origin allowlist above is a browser convention, not
    // an authorization check — anything that is not a browser simply sets the
    // header — so it decides nothing about cost. This does.
    let handle = "";
    try {
      // Dynamic import because this file is CommonJS and authorization.mjs is
      // not. A static `import` here loads as nothing and the route 404s.
      const { authorize, getHandleOrEmail } = await import(
        "../../backend/authorization.mjs"
      );
      const user = await Promise.race([
        authorize(event.headers),
        new Promise((_, reject) =>
          setTimeout(() => reject(new Error("auth timeout")), AUTH_TIMEOUT_MS),
        ),
      ]);
      if (user?.sub) {
        const handleOrEmail = await getHandleOrEmail(user.sub);
        if (typeof handleOrEmail === "string" && handleOrEmail.startsWith("@")) {
          handle = handleOrEmail.slice(1);
        }
      }
    } catch (err) {
      // An unreachable Auth0 must not take the endpoint down with it. A caller
      // we cannot identify is treated as anonymous, which is the cheap path —
      // failing closed here would break `make` and `paint` for signed-in users
      // during someone else's outage, and failing open would be the bug we are
      // fixing.
      console.log("🔓 ask: treating as anonymous —", err.message);
    }

    // A handle that has spent its day is served exactly like a visitor: the
    // cheap model, the small ceiling. Running out drops the tier, it does not
    // close the door — `make` and `paint` keep working, they just stop costing
    // what the good models cost. A budget that becomes an outage is a worse
    // product than no budget at all.
    let spent = null;
    if (handle) {
      try {
        const { checkBudget } = await import("../../backend/ai-budget.mjs");
        spent = await checkBudget(handle);
      } catch (err) {
        console.log("🪙 budget unavailable —", err.message);
      }
    }
    const overBudget = Boolean(spent?.exhausted);

    if (LOCAL_URL) {
      // Nothing is being bought, so there is no tier to drop to and no
      // allowance to spend.
      console.log(`🏠 ${model} at ${LOCAL_URL}`);
    } else if (!handle || overBudget) {
      if (model !== ANONYMOUS_MODEL) {
        const why = overBudget
          ? `@${handle} over budget (${spent.used}/${spent.budget} today)`
          : "Anonymous";
        console.log(`🪙 ${why} — ${model} → ${ANONYMOUS_MODEL}`);
        model = ANONYMOUS_MODEL;
      }
      max_tokens = Math.min(max_tokens, ANONYMOUS_MAX_TOKENS);
    } else {
      const left = spent ? ` · ${spent.remaining}/${spent.budget} left today` : "";
      console.log(`🪙 @${handle} — ${model}${left}`);
    }

    
    // Set appropriate token limits for Claude models
    if (model.includes("claude")) {
      max_tokens = 4096; // 4096; // Claude models get 1024 tokens for code generation
      temperature = 1;
      console.log("♦️ Using tokens for Claude:", max_tokens);
      console.log("🌡️ Temperature:", temperature);
    }

    // Check if it's a Claude model
    const isClaudeModel = model.includes("claude");
    
    // Operational metadata only; conversation text does not belong in logs.
    console.log(`🤖 Model: ${model} ${LOCAL_URL ? '(local)' : isClaudeModel ? '(Anthropic)' : '(OpenAI)'} · ${messages.length} messages`);
    
    if (isClaudeModel) {
      return handleClaudeRequest(messages, model, temperature, top_p, max_tokens, origin, handle);
    } else {
      // OpenAI request
      if (!LOCAL_URL && !process.env.OPENAI_API_KEY) {
        console.error("OPENAI_API_KEY not configured");
        return {
          statusCode: 500,
          headers: { "Content-Type": "text/plain" },
          body: "OpenAI API not configured",
        };
      }

      // Use max_completion_tokens for o1 models and other reasoning models, max_tokens for standard models
      const payload = {
        model,
        messages,
        temperature,
        top_p,
        frequency_penalty: 0,
        presence_penalty: 0,
        stream: true,
        stream_options: { include_usage: true }, // Request usage data in stream
        n: 1,
      };

      // Add the appropriate token limit parameter based on model
      // o1 models and some newer models require max_completion_tokens
      if (model.startsWith('o1') || model.includes('o4') || model.startsWith('o4')) {
        payload.max_completion_tokens = max_tokens;
        // o1 models also don't support temperature and top_p
        if (model.startsWith('o1') || model.startsWith('o4')) {
          delete payload.temperature;
          delete payload.top_p;
        }
      } else {
        payload.max_tokens = max_tokens;
      }

      // Add timeout and connection error handling
      const controller = new AbortController();
      const timeoutId = setTimeout(() => controller.abort(), LOCAL_URL ? LOCAL_TIMEOUT_MS : 30000);

      let res;
      try {
        res = await fetch(`${LOCAL_URL || "https://api.openai.com/v1"}/chat/completions`, {
          method: "POST",
          headers: {
            "Content-Type": "application/json",
            ...(LOCAL_URL ? {} : { Authorization: `Bearer ${process.env.OPENAI_API_KEY}` }),
          },
          body: JSON.stringify(payload),
          signal: controller.signal,
        });
        clearTimeout(timeoutId);
      } catch (error) {
        clearTimeout(timeoutId);
        console.error("OpenAI fetch error:", error);
        
        // Handle specific error types
        if (error.name === 'AbortError') {
          return {
            statusCode: 408,
            headers: { "Content-Type": "text/plain" },
            body: "Request timeout",
          };
        }
        
        if (error.code === 'ECONNRESET' || error.message.includes('ECONNRESET')) {
          return {
            statusCode: 503,
            headers: { "Content-Type": "text/plain" },
            body: "Connection reset by server",
          };
        }
        
        return {
          statusCode: 500,
          headers: { "Content-Type": "text/plain" },
          body: "Network error",
        };
      }

      if (!res.ok) {
        const errorData = await res.json();
        console.error("Request failed:", errorData);
        return {
          statusCode: 500,
          headers: { "Content-Type": "text/plain" },
          body: "Error",
        };
      }

      const stream = new ReadableStream({
        async start(controller) {
          let buffer = "";
          let tokenUsage = null;

          try {
            const reader = res.body.getReader();
            
            while (true) {
              let result;
              try {
                result = await reader.read();
              } catch (readError) {
                console.error("Stream read error:", readError);
                if (readError.code === 'ECONNRESET' || readError.message.includes('ECONNRESET')) {
                  controller.enqueue(new TextEncoder().encode("\n\n[Connection lost - partial response]"));
                }
                break;
              }
              
              if (result.done) break;
              
              buffer += new TextDecoder().decode(result.value);

              let boundary = buffer.indexOf("\n\n");
              while (boundary !== -1) {
                const part = buffer.slice(0, boundary).trim();
                buffer = buffer.slice(boundary + 2);
                boundary = buffer.indexOf("\n\n");

                if (part.startsWith("data: ")) {
                  const jsonString = part.slice(6).trim();
                  if (jsonString === "[DONE]") {
                    // Log token usage before closing
                    if (tokenUsage) {
                      const inputTokens = tokenUsage.prompt_tokens || 0;
                      const outputTokens = tokenUsage.completion_tokens || 0;
                      const totalTokens = inputTokens + outputTokens;
                      const maxTokens = max_tokens;
                      // 🪙 See the Claude path — same reasoning, same numbers,
                      // different spelling of the usage object.
                      if (handle && !LOCAL_URL) {
                        import("../../backend/ai-budget.mjs")
                          .then(({ recordUsage }) => recordUsage(handle, totalTokens, { model }))
                          .catch(() => {});
                      }
                      
                      // Create visual progress bar for output tokens vs limit
                      const outputProgress = Math.min(outputTokens / maxTokens, 1.0);
                      const barLength = 20;
                      const filledBars = Math.floor(outputProgress * barLength);
                      
                      // Terminal escape codes for colors
                      const colors = {
                        green: '\x1b[32m',
                        orange: '\x1b[33m',
                        red: '\x1b[31m',
                        reset: '\x1b[0m'
                      };
                      
                      // Color coding: green if under 80%, orange if 80-95%, red if over 95%
                      let color = colors.green;
                      if (outputProgress > 0.95) color = colors.red;
                      else if (outputProgress > 0.8) color = colors.orange;
                      
                      const outputBar = color + '█'.repeat(filledBars) + colors.reset + colors.red + '█'.repeat(barLength - filledBars) + colors.reset;
                      const percentage = Math.round(outputProgress * 100);
                      
                      console.log(`📊 OpenAI Tokens: In:${inputTokens} Out:${outputTokens}/${maxTokens} ${outputBar} ${percentage}%`);
                      
                      // Check if OpenAI hit the maximum token limit (100% usage)
                      if (outputTokens === maxTokens) {
                        console.log(`🚨 OpenAI hit maximum token limit: ${outputTokens}/${maxTokens} tokens`);
                        // Send error message to client for compilation error handling
                        const errorMessage = "COMPILATION ERROR: Maximum tokens reached - response truncated";
                        controller.enqueue(new TextEncoder().encode(errorMessage));
                      }
                    } else {
                      // No token usage data available from OpenAI - log that we completed without usage info
                      console.log(`📊 OpenAI Tokens: Usage data not available (limit: ${max_tokens}) - Stream completed successfully`);
                    }
                    controller.close();
                    return;
                  }
                  try {
                    const json = JSON.parse(jsonString);
                    
                    // Capture token usage if present (can appear in final chunks)
                    if (json.usage) {
                      tokenUsage = json.usage;
                      // console.log("🔍 Found token usage:", tokenUsage);
                    }
                    
                    // Also check for usage in choices (some OpenAI responses put it there)
                    if (json.choices?.[0]?.usage) {
                      tokenUsage = json.choices[0].usage;
                      // console.log("🔍 Found token usage in choices:", tokenUsage);
                    }
                    
                    const text = json.choices[0]?.delta?.content || "";
                    if (text) {
                      controller.enqueue(new TextEncoder().encode(text));
                    }
                  } catch (e) {
                    console.error("Error parsing part:", e);
                    // Don't error the whole stream for one bad event
                  }
                }
              }
            }
            
            controller.close();
          } catch (e) {
            console.error("Stream error:", e);
            
            // Try to send a helpful error message to the client
            try {
              if (e.code === 'ECONNRESET' || e.message.includes('ECONNRESET')) {
                controller.enqueue(new TextEncoder().encode("\n\n[Connection reset - response may be incomplete]"));
              } else {
                controller.enqueue(new TextEncoder().encode("\n\n[Stream error occurred]"));
              }
            } catch (controllerError) {
              console.error("Error enqueueing error message:", controllerError);
            }
            
            // Close the stream gracefully instead of erroring
            try {
              controller.close();
            } catch (closeError) {
              console.error("Error closing controller:", closeError);
              controller.error(e);
            }
          }
        },
      });

      return {
        headers: {
          "Content-Type": "text/event-stream",
          "Access-Control-Allow-Origin": origin,
        },
        statusCode: 200,
        body: stream,
      };
    }
  } catch (error) {
    console.error("Failed to process the request:", error);
    return {
      statusCode: 500,
      headers: { "Content-Type": "text/plain" },
      body: "Error",
    };
  }
});
