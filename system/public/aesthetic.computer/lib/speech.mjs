import { sungKey, readySungLabel, sungLabel, sungShape } from "./aesthetivox.mjs";
import { speechCaption } from "./speech-caption.mjs";
// Speech, 23.08.09.15.50
// A thin API over the web speech synthesis API,
// with cloud support.

const synth = window.speechSynthesis;

const speakAPI = {}; // Will get `audioContext` and `playSfx`;

// Track in-flight fetches to prevent duplicate requests
const pendingFetches = new Map(); // label -> Promise

const warmingNotes = new Map();
let nextNoteId = 0;

function playDud(opts) {
  const rate = speakAPI.audioContext.sampleRate;
  const label = "clock:dud:" + rate;
  if (!speakAPI.sfx[label]) {
    const buffer = speakAPI.audioContext.createBuffer(1, Math.ceil(rate * 0.035), rate);
    const pcm = buffer.getChannelData(0);
    for (let i = 0; i < pcm.length; i++) {
      const t = i / rate;
      pcm[i] = 0.23 * Math.sin(2 * Math.PI * 120 * t) * Math.min(1, t / 0.002) * (1 - i / pcm.length) ** 3;
    }
    speakAPI.sfx[label] = buffer;
  }
  speakAPI.playSfx?.(label + "_" + nextNoteId++, label, { volume: opts.volume ?? 1, pan: opts.pan, deadline: opts.deadline, at: opts.at },
    () => { if (!opts.skipCompleted) window.acSEND?.({ type: "speech:completed" }); });
}

let voices = [];

import { utf8ToBase64 } from "./helpers.mjs";

function populateVoiceList() {
  voices = synth?.getVoices().sort(function (a, b) {
    const aname = a.name.toUpperCase();
    const bname = b.name.toUpperCase();
    if (aname < bname) {
      return -1;
    } else if (aname == bname) {
      return 0;
    } else {
      return 1;
    }
  });
  // console.log("🗣️ Available voices:", voices);
}

populateVoiceList();

if (synth?.onvoiceschanged !== undefined) {
  synth.onvoiceschanged = populateVoiceList;
}

// The language a line is written in, judged from its script, so local speech
// can pick a voice that can actually say it. Latin-script lines return null.
function scriptLanguage(words) {
  if (/[\u3040-\u30ff]/.test(words)) return "ja"; // kana
  if (/[\uac00-\ud7af]/.test(words)) return "ko";
  if (/[\u4e00-\u9fff]/.test(words)) return "zh";
  if (/[\u0400-\u04ff]/.test(words)) return "ru";
  if (/[\u0600-\u06ff]/.test(words)) return "ar";
  if (/[\u0590-\u05ff]/.test(words)) return "he";
  if (/[\u0900-\u097f]/.test(words)) return "hi";
  if (/[\u0e00-\u0e7f]/.test(words)) return "th";
  if (/[\u0370-\u03ff]/.test(words)) return "el";
  return null;
}

// A device voice for `lang` ("ja", "ja-JP"); `set` picks among several.
function voiceFor(lang, set) {
  const want = lang.toLowerCase().replace("_", "-");
  const base = want.split("-")[0];
  const exact = voices.filter((v) => v.lang.toLowerCase().replace("_", "-") === want);
  const same = exact.length ? exact : voices.filter((v) => v.lang.toLowerCase().split(/[-_]/)[0] === base);
  return same.length ? same[set % same.length] : null;
}

// The mode can either be "local", which uses
// the web speech synth API or "server" which uses google cloud
// and returns a mp3 file.

function speak(words, voice, mode = "local", opts = {}) {
  voice ||= "female";
  if (mode === "local" && !synth) {
    window.acSEND?.({type:"speech:error",content:{status:0,provider:"local",message:"Speech synthesis unavailable"}});
    return;
  }
  if (mode === "local") {
    // `queue` lines up behind what is being said; `interrupt` cuts it off.
    if (opts.interrupt) synth.cancel();
    else if (synth.speaking && !opts.queue) {
      console.error("🗣️ Already speaking...");
      return;
    }

    const utterance = new SpeechSynthesisUtterance(words);

    let voiceIndex = 11;
    if (voice.startsWith("female")) voiceIndex = 9;
    if (voice.startsWith("male")) voiceIndex = 10;

    // A line in another language gets a voice for that language: free,
    // on-device and immediate, so pieces can speak text they generate live.
    const lang = opts.lang || scriptLanguage(words);
    const native = lang && voiceFor(lang, parseInt(voice.split(":")[1]) || 0);
    utterance.voice = voices.find(v => v.name === voice) || native || voices[voiceIndex] || voices.find(v => v.default) || voices[0];
    if (native) utterance.lang = native.lang;
    if (opts.lang) utterance.lang = opts.lang;
    if(Number.isFinite(opts.rate))utterance.rate=Math.max(0.1,Math.min(10,opts.rate));
    let caption;
    utterance.onstart = () => {
      caption=speechCaption(words,opts.captions===true);
      window.acSEND?.({type:"speech:started",content:{text:words,voice,mode}});
    };
    utterance.onboundary = event => {
      if(event.name!=="word")return;
      const index=event.charIndex;
      const length=event.charLength || words.slice(index).match(/^\S+/)?.[0].length || 0;
      caption?.boundary(index,length);
      window.acSEND?.({type:"speech:word",content:{text:words,word:words.slice(index,index+length),charIndex:index,charLength:length,elapsed: event.elapsedTime}});
    };
    utterance.onend = () => {
      caption?.end();
      if(!opts.skipCompleted)window.acSEND?.({type:"speech:completed"});
    };
    // console.log("Speaking:", words, utterance.voice);

    utterance.onerror = function (event) {
      caption?.end();
      window.acSEND?.({type:"speech:error",content:{status:0,provider:"local",message:event.error}});
      console.error("🗣️ Speech failure:", event);
    };

    synth.speak(utterance);
  } else if (mode === "cloud") {
    const instTag = opts.instructions ? `:${opts.instructions.slice(0, 32)}` : "";
    const sampleMode = opts.mood !== undefined || opts.tag !== undefined || opts.glyph === true;
    const provider = opts.provider || (sampleMode ? "jeffrey" : "openai");
    const delivery = sampleMode ? JSON.stringify([opts.mood ?? "plain", !!opts.glyph]) : opts.scream ? ":scream" : "";
    const label = `speech:${voice}:${provider}${instTag}${delivery} - ${words}`;

    // For preload-only mode, return a promise that resolves when cached
    let preloadResolve = null;
    const preloadPromise = opts.preloadOnly ? new Promise(resolve => { preloadResolve = resolve; }) : null;

    // Trigger speech playback.
    function play(playbackLabel = label, timing = {}) {
      // If preload-only, just resolve the promise without playing
      if (opts.preloadOnly) {
        if (preloadResolve) preloadResolve(label);
        return;
      }
      
      console.log("🗣️ SPEECH play() called for:", label);
      const id = playbackLabel + "_" + nextNoteId++; // An id for this sample.
      
      // Calculate speed from pitch if provided (frequency in Hz)
      // For musical pitch shifting, we use C4 (261.63Hz) as the base pitch
      // so that note pitches directly correspond to playback speed ratios
      let speed = opts.reverse ? -1 : 1;
      if (isFinite(opts.pitch)) {
        const basePitch = opts.basePitch || 261.63; // C4 - middle C as musical reference
        speed = opts.pitch / basePitch;
        console.log("🗣️ Pitch shift:", { pitch: opts.pitch, basePitch, speed: speed.toFixed(3) });
      } else if (isFinite(opts.speed)) {
        speed = opts.speed;
      }
      
      const vol = isFinite(opts.volume) ? opts.volume : 1;
      console.log("🗣️ SPEECH calling playSfx:", { id: id.substring(0, 50), label: label.substring(0, 50), speed: speed.toFixed(3), vol, targetDuration: opts.targetDuration, hasPlasSfx: !!speakAPI.playSfx });
      
      if (!speakAPI.playSfx) {
        console.error("🗣️ SPEECH ERROR: speakAPI.playSfx is not set!");
        return;
      }
      
      const caption=speechCaption(words,opts.captions===true);
      window.acSEND?.({type:"speech:started",content:{text:words,voice,mode}});
      speakAPI.playSfx(
        id,
        playbackLabel,
        { 
          speed, 
          pan: opts.pan, 
          volume: vol, 
          loop: opts.loop,
          to: timing.to ?? opts.singGate,
          deadline: opts.deadline,
          at: timing.at ?? opts.at,
          targetDuration: opts.targetDuration, // Time stretch to target duration, then pitch shift
        },
        () => {
          caption.end();
          if (!opts.skipCompleted) window.acSEND({ type: "speech:completed" });
        },
      );
    }

    // A beat consumes only ready audio. Fetching and rendering never enqueue playback.
    if (opts.singMidi !== undefined) {
      if (!speakAPI.audioContext || !speakAPI.sfx) return;
      const key = sungKey(speakAPI, label, opts.singMidi, opts.singMilliseconds);
      const warmOnly = opts.preloadOnly || Date.now() > opts.deadline;
      if (readySungLabel(speakAPI, key)) {
        if (warmOnly) return Promise.resolve(key);
        // The vowel goes on the beat; the consonant before it starts early,
        // and the gate still closes where the note's slot says.
        const shape = sungShape(key);
        if (shape && Number.isFinite(opts.at)) {
          const gateMs = (opts.singGate ?? 1) * opts.singMilliseconds;
          play(key, { at: opts.at - shape.lead, to: Math.min(1, (shape.lead + gateMs) / shape.ms) });
        } else play(key);
        return;
      }
      if (!warmOnly) playDud(opts);
      if (!warmingNotes.has(key) && warmingNotes.size < 64) {
        const prepare = async () => {
          if (!speakAPI.sfx[label]) {
            const base = await speak(words, voice, mode, { ...opts, singMidi: undefined, preloadOnly: true });
            if (!base) return null;
          }
          return sungLabel(speakAPI, label, opts.singMidi, opts.singMilliseconds);
        };
        warmingNotes.set(key, prepare().catch(error => {
          window.acSEND?.({ type: "speech:error", content: { provider: "aesthetivox", message: error.message } });
          return null;
        }).finally(() => warmingNotes.delete(key)));
      }
      if (opts.preloadOnly) return warmingNotes.get(key);
      return;
    }

    // Clear a specific cache entry (useful for corrupted samples)
    function clearCache(labelToClear) {
      if (speakAPI.sfx[labelToClear]) {
        delete speakAPI.sfx[labelToClear];
        console.log("🗣️ Cleared cache for:", labelToClear);
      }
    }

    // Check local cache first (in-memory, survives until page reload)
    // Skip local cache if bust option is set or if this label was marked for bust
    const needsBust = opts.bust || speakAPI.bustCache?.has(label);
    if (needsBust) {
      speakAPI.bustCache?.delete(label); // Clear the bust flag after using it
      console.log("🧹 Cache bust for:", label);
    }
    
    // Check if sample is cached AND fully decoded (AudioBuffer, not ArrayBuffer)
    // ArrayBuffer means fetch completed but decode hasn't finished yet
    const cachedSample = speakAPI.sfx[label];
    const isFullyDecoded = cachedSample && !(cachedSample instanceof ArrayBuffer);
    
    if (isFullyDecoded && !needsBust) {
      console.log("🗣️ Local cache hit (decoded):", label);
      // For preloadOnly, immediately resolve since already cached
      if (opts.preloadOnly) {
        return Promise.resolve(label);
      }
      play();
      return;
    }
    
    // If sample exists but is still ArrayBuffer (being decoded), just call play()
    // bios.mjs decodeSfx will properly wait if decode is already in progress
    if (cachedSample && cachedSample instanceof ArrayBuffer) {
      console.log("🗣️ Sample cached as ArrayBuffer, triggering decode via play():", label);
      if (opts.preloadOnly) {
        // For preload, we need to wait for decode - call play which triggers decode
        // but we'll return a promise that resolves when done
        play(); // This triggers the decode
        // Return promise that resolves when no longer ArrayBuffer
        return new Promise((resolve) => {
          const checkDecoded = () => {
            const sample = speakAPI.sfx[label];
            if (sample && !(sample instanceof ArrayBuffer)) {
              resolve(label);
            } else if (sample) {
              setTimeout(checkDecoded, 20);
            } else {
              resolve(null);
            }
          };
          setTimeout(checkDecoded, 10);
        });
      }
      play();
      return;
    }
    
    // Check if there's already a pending fetch for this label
    if (pendingFetches.has(label)) {
      console.log("🗣️ Fetch already pending for:", label);
      const existingPromise = pendingFetches.get(label);
      if (opts.preloadOnly) {
        return existingPromise;
      }
      // Wait for existing fetch to complete, then play
      existingPromise.then(result => { if (result) play(); });
      return;
    }

    // Fetch from server (which has its own CDN cache)
    const payload = {
      from: words,
      voice: voice,
      provider, // "openai" (default) or "google"
      bust: needsBust, // Force regenerate on server if marked
    };

    if (sampleMode) {
      payload.mood = opts.mood ?? "plain";
      payload.tag = opts.tag ?? "say";
      payload.glyph = opts.glyph === true;
    }
    if (opts.instructions) payload.instructions = opts.instructions;
    if (opts.scream) payload.scream = true;
    if (opts.requestId) payload.requestId = opts.requestId;
    if (Number.isInteger(opts.chunkIndex)) payload.chunkIndex = opts.chunkIndex;
    if (Number.isInteger(opts.chunkCount)) payload.chunkCount = opts.chunkCount;

    // Create a promise that resolves when the fetch completes
    let fetchResolve;
    const fetchPromise = new Promise(resolve => { fetchResolve = resolve; });
    pendingFetches.set(label, fetchPromise);

    async function fetchSpeech(retryCount = 0) {
      const controller = new AbortController();
      const timeoutMs = opts.provider === "prutti" || sampleMode ? 120000 : 15000;
      const timeoutId = setTimeout(() => controller.abort(), timeoutMs);
      const host = ``; //window.acDEBUG
      // ? `` // Just use current host, via `netlify.toml`.
      // : "https://ai.aesthetic.computer";

      const headers = { "Content-Type": "application/json" };
      if (opts.provider === "prutti") {
        try {
          const token = opts.authToken
            || window.acTOKEN
            || await window.auth0Client?.getTokenSilently?.();
          if (token) headers.Authorization = `Bearer ${token}`;
        } catch {
          // The server returns the authoritative access error.
        }
      }

      fetch(`${host}/api/say`, {
        method: "POST",
        headers,
        body: JSON.stringify(payload),
        signal: controller.signal,
      })
        .then(async (res) => {
          clearTimeout(timeoutId);
          if (res.status === 200) {
            // console.log("🗣️ Speech response:", res);
            const blob = await res.blob(); // Convert the response to a Blob.
            speakAPI.sfx[label] = await blob.arrayBuffer(); // Cache locally as ArrayBuffer
            console.log("🗣️ Cached locally (ArrayBuffer):", label);
            pendingFetches.delete(label);
            fetchResolve(label);
            
            // Play immediately - bios.mjs playSfx will handle decode waiting
            // Multiple concurrent calls will properly wait for decode in bios.mjs
            play();
          } else {
            console.log("🗣️ Speech fetch failure, status:", res.status, "retry:", retryCount);
            const retryable = res.status === 429 || res.status >= 500;
            if (retryable && retryCount < 3) {
              setTimeout(() => {
                fetchSpeech(retryCount + 1);
              }, 1000 * (retryCount + 1)); // Exponential backoff
            } else {
              console.error("🗣️ Max retries reached for:", label);
              pendingFetches.delete(label);
              fetchResolve(null);
            preloadResolve?.(null); // Resolve with null on failure
              window.acSEND({
                type: "speech:error",
                content: { status: res.status, provider: opts.provider || "openai" },
              });
            }
          }
        })
        .catch((err) => {
          clearTimeout(timeoutId);
          console.error("🗣️ Speech fetch error:", err.name, "retry:", retryCount);
          if (retryCount < 3 && err.name !== 'AbortError') {
            setTimeout(() => {
              fetchSpeech(retryCount + 1);
            }, 1000 * (retryCount + 1)); // Exponential backoff
          } else {
            console.error("🗣️ Giving up on:", label, "after", retryCount, "retries");
            pendingFetches.delete(label);
            fetchResolve(null);
            preloadResolve?.(null); // Resolve with null on failure
            window.acSEND({
              type: "speech:error",
              content: { status: 0, provider: opts.provider || "openai" },
            });
          }
        });
    }

    fetchSpeech();
    
    // Return promise for preload-only mode
    if (preloadPromise) return preloadPromise;
  }
}

export { speak, speakAPI };
