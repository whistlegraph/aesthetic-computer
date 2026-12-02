// Say, 2026.02.02
// A simple test piece for the TTS API.
// Type a word or phrase after `say` to hear it spoken.

/* #region 📚 README
  Usage: say hello                  (default: Jeffrey PVC)
         say how are you today
         say:openai hello           (OpenAI gpt-4o-mini-tts)
         say:openai:male hi there
         say:google hello           (Google Cloud TTS)
         say:google:female hi there
         say:eleven hello           (ElevenLabs premade voices)
         say:jeffrey hello          (explicit Jeffrey PVC — same as default)
         say:jeffrey:scream AHHH    (screaming variant of Jeffrey)

  All utterances are cached to the art.aesthetic.computer CDN under
  `tts-cache/` (jeffrey gets its own subfolder `tts-cache/jeffrey/`).
  Each cached MP3 has the original text + voice stamped as S3 metadata,
  so you can rehydrate the catalog later by listing the bucket.

  Every TTS request is also logged to the `sayings` MongoDB collection
  (one doc per call): { text, provider, voice, voiceSpec, scream,
  instructions, cacheKey, url, cached, when }. Group by `cacheKey` to
  get the catalog of unique sayings; filter by `provider: "jeffrey"`
  to get just Jeffrey's archive.
#endregion */

import { voiceMoods } from "../lib/voice-moods.mjs";

let mood;
let text = "";
let lastSpoken = "";
let status = "idle"; // idle, speaking, error
let provider = "jeffrey"; // default: Jeffrey PVC — switch via colon (say:openai, say:google, say:eleven)
let gender = "neutral";
let instructions = null;
let scream = false;

// 🥾 Boot
function boot({ params, colon }) {
  // Get text from URL params (e.g., `say hello world`)
  if (params.length > 0) {
    text = params.join(" ");
  }
  
  // Parse colon options (e.g., `say:google:male hello`)
  // colon can be a string or array depending on format
  if (colon) {
    const parts = Array.isArray(colon) ? colon : [colon];
    for (const part of parts) {
      if (Object.hasOwn(voiceMoods, part) && part !== "scream") mood = part;
      else if (part === "google") provider = "google";
      else if (part === "openai") provider = "openai";
      else if (part === "eleven") provider = "eleven";
      else if (part === "jeffrey") provider = "jeffrey";
      else if (part === "male") gender = "male";
      else if (part === "female") gender = "female";
      else if (part === "scream") {
        scream = true;
        if (provider === "openai") {
          instructions = "Deliver this as a blood-curdling scream. Shriek at the absolute top of your lungs with your voice cracking. Pure primal rage. Do NOT speak normally — only scream, raw and unhinged.";
        } else if (provider !== "eleven" && provider !== "jeffrey") {
          provider = "eleven"; // Default scream to ElevenLabs premade voices
        }
      }
    }
    console.log(`Provider: ${provider}, Gender: ${gender}`);
  }
}

// 🎨 Paint
function paint({ wipe, ink, write, screen }) {
  wipe(32, 16, 64); // Dark purple background
  
  // Note: Top-left corner is reserved for prompt HUD label
  
  // Provider indicator (below HUD area)
  const providerColor = scream
    ? "red"
    : provider === "jeffrey"
      ? "magenta"
      : provider === "eleven"
        ? "orange"
        : provider === "google"
          ? "cyan"
          : "lime";
  const providerLabel = scream ? `[${provider} SCREAM]` : `[${provider}]`;
  ink(providerColor).write(providerLabel, { x: 6, y: 18 });

  // Instructions
  ink("gray").write("say <words>", { x: 6, y: 32 });
  ink("gray").write("say:jeffrey · say:google · say:male", { x: 6, y: 44 });
  
  // Current text
  if (text) {
    ink("yellow").write(`"${text}"`, { center: "xy" });
  } else {
    ink("gray").write("(no text)", { center: "xy" });
  }
  
  // Status
  const statusY = screen.height - 14;
  if (status === "speaking") {
    ink("lime").write("Speaking...", { x: 6, y: statusY });
  } else if (status === "error") {
    ink("red").write("Error!", { x: 6, y: statusY });
  } else if (lastSpoken) {
    ink("green").write(`✓ "${lastSpoken}"`, { x: 6, y: statusY });
  } else {
    ink("gray").write("Tap to speak", { x: 6, y: statusY });
  }
}

// 🎪 Act
function act({ event: e, speak }) {
  // Speak on every tap (sampler style - can overlap!)
  if (e.is("touch") && text) {
    status = "speaking";
    
    const voice = `${gender}:0`;
    
    console.log(`🗣️ Speaking: "${text}" with ${provider}, voice: ${voice}${scream ? " [SCREAM]" : ""}`);
    speak(text, voice, "cloud", {
      volume: 1,
      provider,
      ...(provider === "jeffrey" && (mood || scream) ? { mood: scream ? "scream" : mood, tag: "say" } : {}),
      instructions,
      scream,
    });
  }
  
  // Handle speech completion (just for status display)
  if (e.is("speech:completed")) {
    status = "idle";
    lastSpoken = text;
  }
}

// 📰 Meta
function meta() {
  return {
    title: "Say",
    desc: "Test the text-to-speech API.",
  };
}

export { boot, paint, act, meta };
