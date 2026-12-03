/* global currentFrame, sampleRate, currentTime */

// import * as sine from "./sound/sine.js";
import { volume } from "./sound/volume.mjs";
import { checkPackMode } from "./pack-mode.mjs";
import Synth from "./sound/synth.mjs";
import { UiHrtf } from "./sound/ui-hrtf.mjs";
import Bubble from "./sound/bubble.mjs";
import Fart from "./sound/fart.mjs";
import { createOrganic } from "./sound/organic.mjs";
import { lerp, within, clamp } from "./num.mjs";

const { abs, round, floor } = Math;

// Helpful Info:

// For basic audio waveform algorithms see: https://github.com/Flarp/better-oscillator/blob/master/worklet.js
// And read about: https://en.wikipedia.org/wiki/Oscillator_sync#Hard_Sync

// Retrieve the currentFrame or currentTime (in seconds);
// console.log("Current frame:", currentFrame, currentTime);
// See also: https://developer.mozilla.org/en-US/docs/Web/API/AudioWorkletGlobalScope

// Also, many parameters can be used and configured:
// https://developer.mozilla.org/en-US/docs/Web/API/AudioWorkletNode/parameters
// TODO: Use parameters to change properties of square over time and eventually add more nodes.

// Global reverb constants!
const delayTime = 0.12; // 120ms base delay for more obvious reflections
const feedback = 0.6; // 60% feedback for long tail
const mix = 0.5; // 50% reverb added (now additive, not replacing dry)

// Global room/reverb state
let roomEnabled = false;
let roomMix = 0.5; // Default reverb amount when enabled (additive)
let roomFeedback = 0.6; // Default feedback (long tail)

// Global glitch state
let glitchEnabled = false;
let glitchMix = 0.65; // Blend of glitch signal
let glitchCrush = 6; // Bit depth (2-12)
let glitchRate = 1600; // Sample hold rate (Hz)
let glitchJitter = 0.15; // Jitter in hold length (0-1)

const sampleStore = {}; // A global store for sample buffers previously added.

class SpeakerProcessor extends AudioWorkletProcessor {
  // TODO: Fix current Firefox bug with private fields: https://bugzilla.mozilla.org/show_bug.cgi?id=1435826
  #ticks;
  #lastTime;

  #bpm;
  #bpmInSec;

  #running = {};
  #queue = [];

  #currentWaveformLeft = [];
  #currentWaveformRight = [];
  #currentAmplitudeLeft = [];
  #currentAmplitudeRight = [];

  // Memory monitoring
  #memoryCheckCounter = 0;
  #lastMemoryCheck = 0;
  
  // Analysis throttling
  #analysisCounter = 0;
  
  // Performance monitoring for mobile devices
  #performanceMode = 'auto'; // 'auto', 'low', 'disabled'
  #processingTimeHistory = [];
  #lastProcessingTime = 0;
  #lastTelemetryTime = 0;

  // Frequency analysis
  #frequencyBandsLeft = [];
  #frequencyBandsRight = [];
  #fftBufferLeft = [];
  #fftBufferRight = [];
  #fftSize = 512; // Reduced from 1024 for better mobile performance

  // Beat detection variables
  #energyHistory = []; // Track energy over time for beat detection
  #energyHistorySize = 20; // Reduced from 43 for better mobile performance
  #beatSensitivity = 1.15; // Lower, more sensitive threshold (was 1.3)
  #adaptiveThreshold = 1.15; // Dynamic threshold that adapts
  #lastBeatTime = 0;
  #beatCooldown = 0.08; // Shorter cooldown for more responsive detection (was 0.1)
  #currentBeat = false;
  #beatStrength = 0;
  #recentEnergyPeaks = []; // Track recent energy peaks for adaptive threshold
  #energyVariance = 0; // Track energy variance for dynamic sensitivity

  #mixDivisor = 1;

  // 🍿 Pop (discontinuity) listener state.
  #popPrev = 0;
  #popCount = 0;
  #popMax = 0;
  #popEvents = [];
  #popLastReport = 0;

  // Demand gate for frequency analysis (see get-frequencies).
  #lastFrequencyRequest = -10;

  #reverbLeft;
  #reverbRight;

  // Glitch effect state
  #glitchHoldCounter = 0;
  #glitchHoldSamples = 1;
  #glitchHeldLeft = 0;
  #glitchHeldRight = 0;
  
  // VST Bridge Mode - sends samples to plugin instead of Web Audio output
  #vstBridgeEnabled = false;
  #vstSampleBuffer = { left: [], right: [] };
  #vstBufferSize = 128; // Send samples in chunks

  constructor(options) {
    console.log("🔊 Sound Synthesis Worklet CONSTRUCTOR, bpm:", options.processorOptions.bpm);
    // console.log("🎼 Sample rate:", sampleRate);

    super();

    this.#lastTime = currentTime;

    this.#bpm = options.processorOptions.bpm;
    this.#bpmInSec = 60 / this.#bpm;
    this.#ticks = this.#bpmInSec;
    console.log("🔊 Worklet initialized: bpm=", this.#bpm, "bpmInSec=", this.#bpmInSec, "ticks=", this.#ticks);

    volume.amount.val = 0.9; // Set global volume.

    this.#reverbLeft = new Reverb(sampleRate, delayTime, feedback, mix);
    this.#reverbRight = new Reverb(sampleRate, delayTime, feedback, mix);

    this.#glitchHoldSamples = Math.max(1, Math.floor(sampleRate / glitchRate));

    // Change BPM, or queue up an instrument note.
    const gmSamples = new Map();
    this.port.onmessage = (e) => {
      const msg = e.data;
      if (msg.type === "gm:buffer") {
        gmSamples.delete(msg.evict);
        gmSamples.set(msg.key, msg.samples);
        return;
      }
      // Send waveform data to `bios`.
      if (msg.type === "get-waveforms") {
        this.port.postMessage({
          type: "waveforms",
          content: {
            left: this.#currentWaveformLeft,
            right: this.#currentWaveformRight,
          },
        });
        return;
      }

      if (msg.type === "get-amplitudes") {
        this.port.postMessage({
          type: "amplitudes",
          content: {
            left: this.#currentAmplitudeLeft,
            right: this.#currentAmplitudeRight,
          },
        });
        return;
      }

      if (msg.type === "get-frequencies") {
        this.#lastFrequencyRequest = currentTime; // Re-arms the analysis gate
        this.port.postMessage({
          type: "frequencies",
          content: {
            left: this.#frequencyBandsLeft,
            right: this.#frequencyBandsRight,
            beat: {
              detected: this.#currentBeat,
              strength: this.#beatStrength,
              timestamp: currentTime
            }
          },
        });
        return;
      }

      if (msg.type === "volume") {
        const nextVolume = clamp(msg.value ?? msg.content ?? msg.data ?? 1, 0, 1);
        volume.amount.val = nextVolume;
        return;
      }

      // 🎛️ VST Bridge Mode - enable/disable sending samples to native plugin
      if (msg.type === "vst:enable") {
        this.#vstBridgeEnabled = true;
        console.log("🎛️ VST Bridge Mode ENABLED - routing audio to plugin");
        this.#report("vst:enabled", { enabled: true, sampleRate });
        return;
      }
      
      if (msg.type === "vst:disable") {
        this.#vstBridgeEnabled = false;
        this.#vstSampleBuffer = { left: [], right: [] };
        console.log("🎛️ VST Bridge Mode DISABLED - routing audio to Web Audio");
        this.#report("vst:disabled", { enabled: false });
        return;
      }
      
      if (msg.type === "vst:get-samples") {
        // Return buffered samples and clear buffer
        const samples = { 
          left: [...this.#vstSampleBuffer.left], 
          right: [...this.#vstSampleBuffer.right] 
        };
        this.#vstSampleBuffer.left = [];
        this.#vstSampleBuffer.right = [];
        this.port.postMessage({ type: "vst:samples", content: samples });
        return;
      }

      if (msg.type === "performance:mode") {
        const mode = msg.content?.mode ?? msg.mode;
        if (mode === "auto" || mode === "low" || mode === "disabled") {
          this.#performanceMode = mode;
        }
        return;
      }

      // Reset the metronome beat.
      if (msg.type === "beat:skip") {
        console.log("🎼 Beat skipped");
        this.#ticks = 0;
        this.#report("metronome", currentTime);
        return;
      }

      // Process beat message with sound arrays (sounds, bubbles, kills)
      if (msg.type === "beat") {
        const soundData = msg.content;
        
        // Process bubbles array
        if (soundData.bubbles) {
          soundData.bubbles.forEach(bubbleData => {
            const bubble = new Bubble(
              bubbleData.radius,
              bubbleData.rise,
              bubbleData.volume,
              bubbleData.pan,
              bubbleData.id,
            );

            // Track bubble by ID if provided
            if (bubbleData.id !== undefined) {
              this.#running[bubbleData.id] = bubble;
            }

            this.#queue.push(bubble);
          });
        }

        // Process farts array
        if (soundData.farts) {
          soundData.farts.forEach(fartData => {
            const fart = new Fart(
              fartData.pressure,
              fartData.pitch,
              fartData.rasp,
              fartData.volume,
              fartData.pan,
              fartData.id,
            );

            // Track fart by ID if provided
            if (fartData.id !== undefined) {
              this.#running[fartData.id] = fart;
            }

            this.#queue.push(fart);
          });
        }

        // 🐾 Organic voices: { id, kind, params }
        if (soundData.organics) {
          for (const o of soundData.organics) this.#organic(o);
        }

        // Process sounds array (existing logic should handle this via other messages)
        
        // Process kills array
        if (soundData.kills) {
          soundData.kills.forEach(killData => {
            this.#running[killData.id]?.kill(killData.fade);
            this.#running[killData.id] = undefined;
            delete this.#running[killData.id];
          });
        }
        
        return;
      }

      // New BPM
      if (msg.type === "new-bpm") {
        this.#bpm = msg.data;
        this.#bpmInSec = 60 / this.#bpm;
        // console.log("🎼 New BPM:", this.#bpm);
        return;
      }

      if (msg.type === "get-progress") {
        // ⏰ Compute actual sound progress from 0->1 here by looking up the id
        const soundInstance = this.#running[msg.content];
        const progressValue = soundInstance?.progress();
        
        // 🎵 PROGRESS SYNC LOGGING - Critical for timeline sync accuracy
        if (soundInstance && progressValue !== undefined) {
          const playDuration = currentTime - (soundInstance.startTime || 0);
          // console.log(`🎵 PROGRESS_REPORT: id=${msg.content}, progress=${progressValue.toFixed(6)}, duration=${playDuration.toFixed(3)}s, time=${currentTime.toFixed(6)}s`);
          
          // Detect if sound has stopped unexpectedly (progress goes to 0 while playing)
          if (progressValue === 0 && playDuration > 0.1) {
            console.warn(`🎵 AUDIO_STOPPED: Sound ${msg.content} progress reset to 0 after ${playDuration.toFixed(3)}s`);
          }
        }
        
        this.#report("progress", {
          id: msg.content,
          progress: progressValue,
          duration: soundInstance?.totalDuration || 0,
          timestamp: currentTime
        });
        return;
      }

      // Update properties of an existing sound, if found.
      if (msg.type === "update") {
        const soundInstance = this.#running[msg.data.id];
        // console.log(`📻 SPEAKER update: id=${msg.data.id}, found=${!!soundInstance}, props=${JSON.stringify(msg.data.properties)}`);
        soundInstance?.update(msg.data.properties);
        return;
      }

      // 🫧 Bubble-specific update handler
      if (msg.type === "bubble:update") {
        const soundInstance = this.#running[msg.content.id];
        // console.log(`📻 SPEAKER bubble:update: id=${msg.content.id}, found=${!!soundInstance}, props=${JSON.stringify(msg.content.properties)}`);
        soundInstance?.update(msg.content.properties);
        return;
      }

      // 💨 Fart-specific update handler
      if (msg.type === "fart:update") {
        const soundInstance = this.#running[msg.content.id];
        // console.log(`📻 SPEAKER fart:update: id=${msg.content.id}, found=${!!soundInstance}, props=${JSON.stringify(msg.content.properties)}`);
        soundInstance?.update(msg.content.properties);
        return;
      }

      // 🔄 Update sample buffer for a labeled sample and any running sounds using it
      if (msg.type === "sample:update") {
        const { label, buffer } = msg.data;
        const runningIds = Object.keys(this.#running);
        const runningLabels = Object.values(this.#running).map(s => s?.sampleLabel).filter(Boolean);
        // console.log(`🔴 SPEAKER: sample:update for "${label}", running: ${runningIds.length} sounds, labels: [${runningLabels.join(', ')}]`);
        // Update the stored sample buffer
        if (sampleStore[label]) {
          sampleStore[label] = buffer;
          // console.log(`🔴 SPEAKER: Updated sampleStore["${label}"]`);
        }
        // Update all running sounds that are using this sample
        let updatedCount = 0;
        Object.values(this.#running).forEach((sound) => {
          if (sound && sound.sampleLabel === label) {
            // console.log(`🔴 SPEAKER: Updating synth buffer for label="${label}", sound.id=${sound.id}`);
            sound.update({ sampleData: buffer });
            updatedCount++;
          }
        });
        // console.log(`🔴 SPEAKER: Updated ${updatedCount} running sounds`);
        return;
      }

      // Update custom generator for a custom synth
      if (msg.type === "update-generator") {
        // console.log("🎨 Got custom generator update!", msg.data);
        this.#running[msg.data.id]?.setCustomGenerator(msg.data.generator);
        return;
      }

      // 💀 Kill an existing sound.
      if (msg.type === "kill") {
        // Try and kill the sound if it exists, linearly over 'fade' seconds.
        this.#running[msg.data.id]?.kill(msg.data.fade);
        this.#running[msg.data.id] = undefined; // then compact the array.
        delete this.#running[msg.data.id];
        return;
      }

      // Kill all pervasive sounds.
      if (msg.type === "kill:all") {
        const running = this.#running;
        Object.keys(running).forEach((key) => {
          running[key]?.kill();
          delete running[key];
        });
        return;
      }

      // 🏠 Room/Reverb control
      if (msg.type === "room:toggle") {
        roomEnabled = !roomEnabled;
        console.log("🏠 ROOM TOGGLE:", roomEnabled ? "ON" : "OFF");
        // Update reverb parameters when toggling on
        if (roomEnabled) {
          this.#reverbLeft = new Reverb(sampleRate, delayTime, roomFeedback, roomMix);
          this.#reverbRight = new Reverb(sampleRate, delayTime, roomFeedback, roomMix);
          console.log("🏠 Reverb created with mix:", roomMix, "feedback:", roomFeedback);
        }
        this.#report("room:state", { enabled: roomEnabled, mix: roomMix, feedback: roomFeedback });
        return;
      }

      if (msg.type === "room:set") {
        const data = msg.data || {};
        if (data.enabled !== undefined) roomEnabled = data.enabled;
        if (data.mix !== undefined) roomMix = clamp(data.mix, 0, 1);
        if (data.feedback !== undefined) roomFeedback = clamp(data.feedback, 0, 0.95);
        // Recreate reverbs with new parameters
        this.#reverbLeft = new Reverb(sampleRate, delayTime, roomFeedback, roomMix);
        this.#reverbRight = new Reverb(sampleRate, delayTime, roomFeedback, roomMix);
        this.#report("room:state", { enabled: roomEnabled, mix: roomMix, feedback: roomFeedback });
        return;
      }

      if (msg.type === "room:get") {
        this.#report("room:state", { enabled: roomEnabled, mix: roomMix, feedback: roomFeedback });
        return;
      }

      // 🧩 Glitch control
      if (msg.type === "glitch:toggle") {
        glitchEnabled = !glitchEnabled;
        console.log("🧩 GLITCH TOGGLE:", glitchEnabled ? "ON" : "OFF");
        this.#report("glitch:state", {
          enabled: glitchEnabled,
          mix: glitchMix,
          crush: glitchCrush,
          rate: glitchRate,
          jitter: glitchJitter,
        });
        return;
      }

      if (msg.type === "glitch:set") {
        const data = msg.data || {};
        if (data.enabled !== undefined) glitchEnabled = data.enabled;
        if (data.mix !== undefined) glitchMix = clamp(data.mix, 0, 1);
        if (data.crush !== undefined) glitchCrush = clamp(round(data.crush), 2, 12);
        if (data.rate !== undefined) glitchRate = clamp(data.rate, 20, 8000);
        if (data.jitter !== undefined) glitchJitter = clamp(data.jitter, 0, 1);
        this.#glitchHoldSamples = Math.max(1, Math.floor(sampleRate / glitchRate));
        this.#report("glitch:state", {
          enabled: glitchEnabled,
          mix: glitchMix,
          crush: glitchCrush,
          rate: glitchRate,
          jitter: glitchJitter,
        });
        return;
      }

      if (msg.type === "glitch:get") {
        this.#report("glitch:state", {
          enabled: glitchEnabled,
          mix: glitchMix,
          crush: glitchCrush,
          rate: glitchRate,
          jitter: glitchJitter,
        });
        return;
      }

      // Clear the full sample cache.
      if (msg.type === "cache:clear") {
        if (typeof msg.label === "string") delete sampleStore[msg.label];
        else for (const k in sampleStore) delete sampleStore[k];
        return;
      }

      // 📢 Sound
      // Fires just once and gets recreated on every call.

      // TODO: 🔥 Smooth out the 'beats' / 'duration' interface switch here.

      if (msg.type === "sound") {
        let duration, attack, decay;

        if (msg.data.beats === Infinity) {
          duration = Infinity;

          attack = msg.data.attack * sampleRate;
          decay = msg.data.decay * sampleRate;
        } else {
          const data = msg.data;

          if (data.beats) {
            duration = round(sampleRate * (this.#bpmInSec * data.beats));
          } else if (data.options.buffer && !duration) {
            // Read the 'from' and 'to' values from msg.data.options here which
            // range from 0->1 to determine the start and stop inside of the sample
            // buffer.

            if (typeof data.options.buffer === "string") {
              data.options.buffer = sampleStore[data.options.buffer];
            } else {
              sampleStore[data.options.label] = data.options.buffer;
            }

            // console.log("Buffer:", data.options.buffer, data.options.label);

            // Ensure 'from' and 'to' are within the valid range [0,1]
            let from = clamp(data.options.from || 0, 0, 1);
            let to = clamp(data.options.to || 1, 0, 1);

            // Swap if from > to so that we always travel in the correct direction
            if (from > to) {
              [from, to] = [to, from];
              data.options.speed = -(data.options.speed || 1); // Reverse speed direction
            }

            // Compute the sample range
            const startSample = round(from * data.options.buffer.length);
            const endSample = round(to * data.options.buffer.length);

            // Add the sample range into options.
            data.options.startSample = startSample;
            data.options.endSample = endSample;

            // Compute duration based on the selected range
            duration = round(
              ((endSample - startSample) /
                abs(data.options.speed || 1) /
                data.options.buffer.sampleRate) *
                sampleRate,
            );
          }

          attack = round(duration * msg.data.attack || 0); // Measured in frames.
          decay = round(duration * msg.data.decay || 0);

          // console.log(
          //   "📻",
          //   "Start sample:",
          //   data.options.startSample,
          //   "End sample:",
          //   data.options.endSample,
          //   "Duration:",
          //   duration,
          //   "Speed",
          //   data.options.speed,
          // );
        }
        // console.log(msg.data);

        // Trigger the sound...

        // TODO: Use the `when` value to trigger the sound here.        //if (msg.data.when === "now") {
          // Prepare options with generator for custom type. Synth reads
          // `tone` from options, so it rides along whether the piece sent
          // a bare tone or a full expression bag (slide, vibrato, ...).
          let synthOptions = { tone: msg.data.tone, ...msg.data.options };
          if (msg.data.type === "gm") synthOptions.samples = gmSamples.get(synthOptions.key);
          if (msg.data.ui && msg.data.type === "sample" && decay > 0) synthOptions.uiEnvelope = true;
          if (msg.data.type === "custom" && msg.data.generator) {
            synthOptions = { ...synthOptions, generator: msg.data.generator };
          }
          
          const sound = new Synth({
            type: msg.data.type,
            id: msg.data.id,
            options: synthOptions,
            duration,
            attack,
            decay,
            volume: msg.data.volume ?? 1,
            pan: msg.data.pan || 0,
          });

          // 🔊 Debug: Log when sample synth is created
          // if (msg.data.type === "sample") {
          //   console.log("🔊 SPEAKER creating sample synth:", { id: msg.data.id?.substring?.(0, 50), duration, volume: msg.data.volume ?? 1, speed: synthOptions.speed, preserveDuration: synthOptions.preserveDuration, queueLengthBefore: this.#queue.length });
          // }

          // if (duration === Infinity && msg.data.id > -1n) {
          this.#running[msg.data.id] = sound; // Index by the unique id.
          // }

          if (msg.data.ui) {
            const pitch = msg.data.type === "sample" ? 440 * synthOptions.speed : synthOptions.tone;
            sound.uiHrtf = new UiHrtf(sampleRate, msg.data.pan, pitch, Math.random, msg.data.body);
          }
          if (msg.data.probe) sound.inputLatencyProbe = msg.data.probe;
          // ⏱️ A sound sent ahead with `at` (context seconds) stays silent
          // until its own frame, so a scored note lands on the sample however
          // the frames that sent it fell.
          if (Number.isFinite(msg.data.at)) sound.startFrame = Math.round(msg.data.at * sampleRate);
          this.#queue.push(sound);
          if (msg.data.probe) {
            this.#report("audio:probe", {
              ...msg.data.probe,
              workletFrame: currentFrame,
              workletTime: currentTime,
              attackFrames: attack,
              attackMs: (attack / sampleRate) * 1000,
              queueLength: this.#queue.length,
              runningCount: Object.keys(this.#running).length,
              sampleRate,
            });
          }
        //} else {
          // Wait and then trigger...
          // console.log("😊 Waiting on sound:", msg.data.when);
        // }

        return;
      }

      //if (msg.type === "sample") {
      //  console.log("Play sample:", msg.data.buffer);

      // const sound = new Synth({
      //   type: "sample",
      //   options: {
      //     buffer: msg.data.buffer,
      //   },
      //   duration,
      //   attack,
      //   decay,
      //   volume: msg.data.volume ?? 1,
      //   pan: msg.data.pan || 0,
      // });

      // this.#queue.push(sound);
      //  return;
      // }      // Bubble works similarly to Square.
      if (msg.type === "bubble") {
        const bubble = new Bubble(
          msg.data.radius,
          msg.data.rise,
          msg.data.volume,
          msg.data.pan,
          msg.data.id,
        );

        // Track bubble by ID if provided
        if (msg.data.id !== undefined) {
          this.#running[msg.data.id] = bubble;
        }

        this.#queue.push(bubble);
        return;
      }

      // Fart works similarly to Bubble - physical modeling synthesis
      if (msg.type === "fart") {
        const fart = new Fart(
          msg.data.pressure,
          msg.data.pitch,
          msg.data.rasp,
          msg.data.volume,
          msg.data.pan,
          msg.data.id,
        );

        // Track fart by ID if provided
        if (msg.data.id !== undefined) {
          this.#running[msg.data.id] = fart;
        }

        this.#queue.push(fart);
        return;
      }

      // 🐾 One message for every organic generator; `kind` picks the class.
      if (msg.type === "organic") {
        this.#organic(msg.data);
        return;
      }
    };
  }

  #organic(data) {
    const voice = createOrganic(data);
    if (!voice) return;
    if (data.id !== undefined) this.#running[data.id] = voice;
    this.#queue.push(voice);
  }
  
  process(inputs, outputs) {
    try {
      // Use global currentTime from AudioWorkletGlobalScope (not this.currentTime which doesn't exist)
      const time = currentTime;
      const startTime = time * 1000;
      
      // Memory monitoring - check every 2 seconds
      this.#memoryCheckCounter++;
      if (this.#memoryCheckCounter >= sampleRate * 2) { // Every 2 seconds
        this.#memoryCheckCounter = 0;
        
        // Performance monitoring - check if we're running slow
        if (this.#processingTimeHistory.length > 0) {
          const avgProcessingTime = this.#processingTimeHistory.reduce((a, b) => a + b, 0) / this.#processingTimeHistory.length;
          
          // If average processing time is > 2ms, disable frequency analysis completely
          if (avgProcessingTime > 2.0 && this.#performanceMode !== 'disabled') {
            console.log('🚨 Disabling frequency analysis due to severe performance issues');
            this.#performanceMode = 'disabled';
          } else if (avgProcessingTime > 1.0 && this.#performanceMode === 'auto') {
            console.log('🐌 Switching to low performance mode for mobile optimization');
            this.#performanceMode = 'low';
          } else if (avgProcessingTime < 0.5 && this.#performanceMode === 'low') {
            console.log('🚀 Switching back to normal performance mode');
            this.#performanceMode = 'auto';
          } else if (avgProcessingTime < 0.3 && this.#performanceMode === 'disabled') {
            console.log('💚 Re-enabling low performance mode');
            this.#performanceMode = 'low';
          }
        }
        
        // Log buffer sizes and memory usage (skip in OBJKT mode)
        // if (!checkPackMode()) {
        //   console.log(`🧠 Memory Check:
        // FFT Buffer Left: ${this.#fftBufferLeft?.length || 0}
        // FFT Buffer Right: ${this.#fftBufferRight?.length || 0}
        // Energy History: ${this.#energyHistory?.length || 0}
        // Queue length: ${this.#queue?.length || 0}
        // Running instruments: ${Object.keys(this.#running || {}).length}
        // Performance mode: ${this.#performanceMode}
        // Avg processing time: ${this.#processingTimeHistory.length > 0 ? (this.#processingTimeHistory.reduce((a, b) => a + b, 0) / this.#processingTimeHistory.length).toFixed(3) : 0}ms`);
        // }
          
        // Check for memory leaks in buffers
        if (this.#fftBufferLeft?.length > this.#fftSize * 2) {
          console.warn('⚠️ FFT buffer growing too large!', this.#fftBufferLeft.length);
        }
        if (this.#energyHistory?.length > this.#energyHistorySize * 2) {
          console.warn('⚠️ Energy history growing too large!', this.#energyHistory.length);
        }
      }

      // 🔬 Telemetry: periodically report queue/running sizes to main thread
      if (time - this.#lastTelemetryTime >= 0.25) {
        this.#lastTelemetryTime = time;
        this.port.postMessage({
          type: "telemetry",
          content: {
            queueLength: this.#queue.length,
            runningCount: Object.keys(this.#running).length,
            performanceMode: this.#performanceMode,
          },
        });
      }
      
      const result = this.#processAudio(inputs, outputs, time);
      
      // Track processing time for performance monitoring
      const processingTime = (time * 1000) - startTime;
      this.#processingTimeHistory.push(processingTime);
      if (this.#processingTimeHistory.length > 100) {
        this.#processingTimeHistory.shift(); // Keep only last 100 measurements
      }
      
      return result;
    } catch (error) {
      console.error('🚨 Audio Worklet Error in process():', error, error?.stack);
      return true; // Keep processor alive
    }
  }

  #processAudio(inputs, outputs, time) {
    // DEBUG: Log that process is running (once per second)
    if (this.#lastTime && Math.floor(time) !== Math.floor(this.#lastTime)) {
      // console.log("🔊 Worklet process running, time:", time.toFixed(2), "ticks:", this.#ticks?.toFixed(3), "bpmInSec:", this.#bpmInSec);
    }
    
    // 🎵 TIMELINE SYNC LOGGING - Track audio worklet timing for mini timeline sync
    // Log audio timing every few seconds to monitor sync drift
    if (Math.floor(time * 10) % 50 === 0) { // Every 5 seconds
      // console.log(`🎵 WORKLET_TIME: ${time.toFixed(6)}s, sampleRate=${sampleRate}, frame=${currentFrame}`);
    }
    
    // 0️⃣ Waveform Tracking
    let waveformLeft = [];
    let waveformRight = [];

    // 1️⃣ Metronome
    const previousTicks = this.#ticks;
    this.#ticks += time - this.#lastTime;
    this.#lastTime = time;

    // const timeTillNextBeat = this.#ticks / this.#bpmInSec;

    if (this.#ticks >= this.#bpmInSec) {
      // 🎵 BEAT SYNC LOGGING - Critical for timeline sync
      // console.log(`🎵 BEAT: ${time.toFixed(6)}s, bpm=${this.#bpm}, interval=${this.#bpmInSec.toFixed(3)}s, tick_overflow=${(this.#ticks - this.#bpmInSec).toFixed(6)}s`);
      this.#ticks = 0;
      this.#report("metronome", time);
    }

    // 2️⃣ Sound generation
    // const input = inputs[0];
    const output = outputs[0];
    
    // Verify outputs are valid
    if (!output || !output[0] || !output[1]) {
      console.error("🚨 Invalid outputs:", outputs, output);
      return true;
    }

    let ampLeft = 0,
      ampRight = 0;

    const waveformSize = round(sampleRate / 200); // * 0.06); // Sample size.
    // TODO:                                ^ Find good rate.
    const waveformRate = 1; // Sample interval.

    // We assume two channels. (0 and 1)
    // Remove finished instruments ONCE per block — filtering inside the
    // per-sample loop reallocated the queue 48,000×/sec. A sound ending
    // mid-block contributes ≤2.7ms of zeros (next() returns 0 when done).
    for (let i = this.#queue.length - 1; i >= 0; i--) {
      const instrument = this.#queue[i];
      if (!instrument.playing && !instrument.uiHrtf?.tail) {
        this.#report("killed", { id: instrument.id });
        if (instrument.id !== undefined) delete this.#running[instrument.id];
        this.#queue.splice(i, 1);
      }
    }

    for (let s = 0; s < output[0].length; s += 1) {
      let voices = 0;

      // Loop through every instrument in the queue and add it to the output.
      for (const instrument of this.#queue) {
        if (instrument.startFrame > currentFrame + s) continue; // Not yet.
        // For now, all sounds are maxed out and mixing happens by dividing by the total length.
        const amplitude = instrument.next(s); // this.#queue.length;
        if (instrument.inputLatencyProbe && Number.isFinite(amplitude) && Math.abs(amplitude) > 0.00001) {
          this.#report("audio:onset", { ...instrument.inputLatencyProbe,
            onsetTime: (currentFrame + s) / sampleRate, sampleRate });
          instrument.inputLatencyProbe = null;
        }

        // 🔊 Debug: Log sample instrument output at key points
        // if (instrument.type === "sample" && s === 0 && this._sampleDebugCounter === undefined) {
        //   this._sampleDebugCounter = 0;
        // }
        // if (instrument.type === "sample" && s === 0) {
        //   this._sampleDebugCounter = (this._sampleDebugCounter || 0) + 1;
        //   if (this._sampleDebugCounter % 100 === 1) {
        //     console.log("🔊 SPEAKER sample output:", { queueLength: this.#queue.length, instrumentType: instrument.type, amplitude, pan: instrument._pan || 0, playing: instrument.playing, vstEnabled: this.#vstBridgeEnabled });
        //   }
        // }

        if (instrument.uiHrtf) {
          instrument.uiHrtf.mix(amplitude, output[0], output[1], s);
        } else {
          output[0][s] += instrument.pan(0, amplitude);
          output[1][s] += instrument.pan(1, amplitude);
        }

        if (instrument.fading) {
          voices += instrument.volume * instrument.fadeGain;
        } else {
          // console.log(instrument, "Volume:", instrument.volume)
          if (instrument.type !== "sample") {
            voices += instrument.volume; // instrument.volume;
          }
        }
      }

      // Auto-mixing for voices.
      voices = Math.max(1, voices);

      // TODO: 🟢 These divisor value need to be consistent in duration with
      //          varying sample rates.
      if (voices > 1) {
        if (!within(0.001, this.#mixDivisor, voices)) {
          if (this.#mixDivisor < voices) {
            this.#mixDivisor *= 1.005;
          } else {
            this.#mixDivisor *= 0.997;
          }
        }
      }

      output[0][s] = volume.apply(output[0][s] / this.#mixDivisor);
      output[1][s] = volume.apply(output[1][s] / this.#mixDivisor);

      // 🍿 Pop listener: a sample-to-sample jump this large is audible as
      // a click/pop. Count + track the worst offender; reported per ~¼s
      // so the jam harness can correlate pops with gestures per window.
      {
        const d = Math.abs(output[0][s] - this.#popPrev);
        if (d > 0.3) {
          this.#popCount += 1;
          if (d > this.#popMax) this.#popMax = d;
          // A count alone says a click happened; these say *what* it was —
          // the two samples that stepped, how many voices were live, and
          // whether the one that ended was mid-release. console.log can't
          // escape an AudioWorklet, so the detail rides the report out.
          if (this.#popEvents.length < 16) {
            const tail = this.#queue[this.#queue.length - 1];
            this.#popEvents.push({
              d: +d.toFixed(4),
              prev: +this.#popPrev.toFixed(4),
              now: +output[0][s].toFixed(4),
              voices: this.#queue.length,
              div: +this.#mixDivisor.toFixed(3),
              fading: tail ? !!tail.fading : null,
              gain: tail?.fadeGain !== undefined ? +tail.fadeGain.toFixed(4) : null,
            });
          }
        }
        this.#popPrev = output[0][s];
      }

      // 🧩 Apply glitch (sample-hold + bitcrush) if enabled
      if (glitchEnabled) {
        if (this.#glitchHoldCounter <= 0) {
          const jitter = glitchJitter ? (Math.random() - 0.5) * glitchJitter * 0.6 : 0;
          const rateSwing = (Math.random() * 0.3 - 0.15) * (0.4 + glitchJitter); // gentle wobble
          const holdSamples = Math.max(
            1,
            Math.floor(this.#glitchHoldSamples * (1 + jitter + rateSwing)),
          );
          this.#glitchHoldCounter = holdSamples;
          // Occasionally refresh the held sample for a soft flutter
          if (Math.random() < 0.08 + glitchJitter * 0.15) {
            this.#glitchHeldLeft = output[0][s];
            this.#glitchHeldRight = output[1][s];
          }
        }
        this.#glitchHoldCounter -= 1;

        const crushLevels = 2 ** Math.max(4, glitchCrush);
        const crushedLeft = Math.round(this.#glitchHeldLeft * crushLevels) / crushLevels;
        const crushedRight = Math.round(this.#glitchHeldRight * crushLevels) / crushLevels;

        // Mild flutter only; avoid crunchy skips
        const skipChance = 0.001 + glitchJitter * 0.01;
        const skipMix = Math.random() < skipChance ? 0.2 : 0;
        const wetMix = glitchMix * (0.15 + Math.random() * 0.25);

        output[0][s] = output[0][s] * (1 - wetMix) + crushedLeft * wetMix;
        output[1][s] = output[1][s] * (1 - wetMix) + crushedRight * wetMix;
        output[0][s] *= 1 - skipMix;
        output[1][s] *= 1 - skipMix;
      }

      // 🏠 Apply room reverb if enabled
      if (roomEnabled) {
        // Debug: log once per second that reverb is active
        if (s === 0 && Math.floor(currentTime) !== this._lastReverbLogTime) {
          this._lastReverbLogTime = Math.floor(currentTime);
          console.log("🏠 REVERB ACTIVE - processing sample, roomEnabled:", roomEnabled);
        }
        output[0][s] = this.#reverbLeft.processSample(output[0][s]);
        output[1][s] = this.#reverbRight.processSample(output[1][s]);
      }

      // 🎛️ VST Bridge Mode - collect samples for native plugin
      if (this.#vstBridgeEnabled) {
        // Log once when VST mode starts affecting output
        if (!this._vstModeWarningLogged) {
          console.warn("⚠️ VST Bridge Mode is ACTIVE - Web Audio output is silenced!");
          this._vstModeWarningLogged = true;
        }
        this.#vstSampleBuffer.left.push(output[0][s]);
        this.#vstSampleBuffer.right.push(output[1][s]);
        
        // Send samples when buffer is full
        if (this.#vstSampleBuffer.left.length >= this.#vstBufferSize) {
          this.#report("vst:samples", {
            left: this.#vstSampleBuffer.left.slice(),
            right: this.#vstSampleBuffer.right.slice(),
            sampleRate: sampleRate
          });
          this.#vstSampleBuffer.left = [];
          this.#vstSampleBuffer.right = [];
        }
        
        // In VST mode, silence the Web Audio output (audio goes to DAW instead)
        output[0][s] = 0;
        output[1][s] = 0;
      }

      // Track the current amplitude of both channels, and get waveform data.
      ampLeft = abs(output[0][s]) > ampLeft ? abs(output[0][s]) : ampLeft;
      ampRight = abs(output[1][s]) > ampRight ? abs(output[1][s]) : ampRight;

      if (s % waveformRate === 0) {
        waveformLeft.push(output[0][s]);
        waveformRight.push(output[1][s]);
      }
    }

    this.#currentWaveformLeft.push(...waveformLeft);
    this.#currentWaveformRight.push(...waveformRight);

    // Remove old samples from the beginning if the buffer exceeds max size.
    if (this.#currentWaveformLeft.length > waveformSize) {
      const excess = this.#currentWaveformLeft.length - waveformSize;
      this.#currentWaveformLeft.splice(0, excess);
      this.#currentWaveformRight.splice(0, excess);
    }

    this.#currentAmplitudeLeft = ampLeft;
    this.#currentAmplitudeRight = ampRight;

    // 🍿 Ship pop counts ~4Hz (must precede the analysis gate below).
    if (this.#popCount > 0 && currentTime - this.#popLastReport > 0.25) {
      this.#report("pops", {
        count: this.#popCount,
        max: +this.#popMax.toFixed(3),
        at: currentTime,
        events: this.#popEvents,
      });
      this.#popCount = 0;
      this.#popMax = 0;
      this.#popEvents = [];
      this.#popLastReport = currentTime;
    }

    // === FREQUENCY ANALYSIS (OPTIMIZED) ===
    // Demand-gated: unless something asked for frequencies in the last
    // 2s, skip ALL analysis work (buffer pushes, slices, FFTs) — a tape
    // pane never visualizes, so this was pure per-pane waste.
    if (currentTime - (this.#lastFrequencyRequest ?? -10) > 2) {
      return true;
    }
    // Add samples to FFT buffers
    this.#fftBufferLeft.push(...output[0]);
    this.#fftBufferRight.push(...output[1]);

    // Keep buffer size manageable (more efficient slice method)
    if (this.#fftBufferLeft.length > this.#fftSize) {
      this.#fftBufferLeft = this.#fftBufferLeft.slice(-this.#fftSize);
      this.#fftBufferRight = this.#fftBufferRight.slice(-this.#fftSize);
    }

    // Reduce analysis frequency to improve performance on mobile devices
    this.#analysisCounter = (this.#analysisCounter || 0) + 1;
    
    // Skip all frequency analysis if performance mode is disabled
    if (this.#performanceMode === 'disabled') {
      return true; // Exit early, keep audio alive without frequency analysis
    }
    
    // Adaptive analysis frequency based on performance mode
    let analysisInterval, beatInterval;
    if (this.#performanceMode === 'low') {
      analysisInterval = 32; // Very infrequent analysis for slow devices
      beatInterval = 64;     // Very infrequent beat detection
    } else {
      analysisInterval = 16; // Normal reduced interval
      beatInterval = 32;     // Normal beat detection interval
    }
    
    // Only analyze when buffer is full and at the appropriate interval
    if (this.#fftBufferLeft.length >= this.#fftSize && this.#analysisCounter % analysisInterval === 0) {
      this.#frequencyBandsLeft = this.#analyzeFrequencies(this.#fftBufferLeft);
      this.#frequencyBandsRight = this.#analyzeFrequencies(this.#fftBufferRight);
      
      // Beat detection even less frequently to preserve audio performance
      if (this.#analysisCounter % beatInterval === 0) {
        this.#detectBeats(this.#fftBufferLeft);
      }
    }    
    if (this._processCallCount <= 3) {
      console.log("🔊 #processAudio END call:", this._processCallCount);
    }
    return true;
  } // End of #processAudio method

  // === FREQUENCY ANALYSIS METHODS ===
  
  // Optimized FFT implementation for mobile performance
  #fft(buffer) {
    const N = buffer.length;
    if (N <= 1) return buffer.map(x => ({ real: x, imag: 0 }));
    
    // Ensure power of 2 and use smaller size for mobile
    const powerOf2 = Math.min(512, Math.pow(2, Math.floor(Math.log2(N))));
    const input = buffer.slice(0, powerOf2);
    
    // Use iterative FFT instead of recursive for better performance
    const result = input.map(x => ({ real: x, imag: 0 }));
    
    // Bit-reverse permutation
    for (let i = 0; i < powerOf2; i++) {
      let j = 0;
      for (let k = 0; k < Math.log2(powerOf2); k++) {
        j = (j << 1) | ((i >> k) & 1);
      }
      if (j > i) {
        [result[i], result[j]] = [result[j], result[i]];
      }
    }
    
    // Iterative FFT
    for (let len = 2; len <= powerOf2; len *= 2) {
      const w = { real: Math.cos(-2 * Math.PI / len), imag: Math.sin(-2 * Math.PI / len) };
      for (let i = 0; i < powerOf2; i += len) {
        let wn = { real: 1, imag: 0 };
        for (let j = 0; j < len / 2; j++) {
          const u = result[i + j];
          const v = {
            real: result[i + j + len / 2].real * wn.real - result[i + j + len / 2].imag * wn.imag,
            imag: result[i + j + len / 2].real * wn.imag + result[i + j + len / 2].imag * wn.real
          };
          result[i + j] = { real: u.real + v.real, imag: u.imag + v.imag };
          result[i + j + len / 2] = { real: u.real - v.real, imag: u.imag - v.imag };
          const temp = { real: wn.real * w.real - wn.imag * w.imag, imag: wn.real * w.imag + wn.imag * w.real };
          wn = temp;
        }
      }
    }
    return result;
  }

  // Analyze frequencies and return structured frequency bands
  #analyzeFrequencies(buffer) {
    if (buffer.length < this.#fftSize) return [];
    
    // Simplified windowing - use rectangular window for better mobile performance
    const windowedBuffer = buffer.slice(0, this.#fftSize);
    
    // Perform FFT
    const fftResult = this.#fft(windowedBuffer);
    
    // Calculate magnitude spectrum with reduced precision for mobile
    const magnitudes = fftResult.map(complex => 
      Math.sqrt(complex.real * complex.real + complex.imag * complex.imag)
    );
    
    // Define frequency bands (in Hz) - Reduced to 8 bands for better mobile performance
    const bands = [
      { name: 'subBass', min: 20, max: 100 },       // Sub Bass & Bass combined
      { name: 'lowMid', min: 100, max: 400 },       // Low Mid combined
      { name: 'mid', min: 400, max: 1000 },         // Mid range
      { name: 'highMid', min: 1000, max: 2500 },    // High Mid combined  
      { name: 'presence', min: 2500, max: 5000 },   // Presence
      { name: 'treble', min: 5000, max: 10000 },    // Treble combined
      { name: 'air', min: 10000, max: 16000 },      // Air frequencies
      { name: 'ultra', min: 16000, max: 20000 }     // Ultra high combined
    ];
    
    // Calculate bin frequency resolution
    const binFreq = sampleRate / this.#fftSize;
    
    // Analyze each frequency band
    return bands.map(band => {
      const startBin = Math.floor(band.min / binFreq);
      const endBin = Math.min(Math.floor(band.max / binFreq), magnitudes.length / 2);
      
      let sum = 0;
      let count = 0;
      for (let i = startBin; i < endBin; i++) {
        sum += magnitudes[i];
        count++;
      }
      
      const amplitude = count > 0 ? sum / count : 0;
      
      // Improved scaling approach for better visualization range
      let scaledAmplitude = amplitude;
      
      // Apply simple power scaling for better dynamic range (reverted to original)
      if (scaledAmplitude > 0) {
        scaledAmplitude = Math.pow(scaledAmplitude, 0.7); // Power scaling only
      }
      
      return {
        name: band.name,
        frequency: { min: band.min, max: band.max },
        amplitude: Math.min(0.9, scaledAmplitude), // Reverted to original 90% clamp
        binRange: { start: startBin, end: endBin }
      };
    });
  }

  // Beat detection using energy-based onset detection
  #detectBeats(buffer) {
    if (buffer.length < this.#fftSize) return;
    
    // Calculate current energy (sum of squares in frequency domain)
    const fftData = this.#fft(buffer);
    let currentEnergy = 0;
    
    // Focus on lower frequencies for beat detection (bass/kick drums)
    const bassEndBin = Math.floor(250 * this.#fftSize / sampleRate); // Up to 250Hz
    for (let i = 1; i < Math.min(bassEndBin, fftData.length / 2); i++) {
      const complex = fftData[i] || { real: 0, imag: 0 };
      currentEnergy += complex.real * complex.real + complex.imag * complex.imag;
    }
    
    // Normalize energy
    currentEnergy = Math.sqrt(currentEnergy / bassEndBin);
    
    // Add to energy history
    this.#energyHistory.push(currentEnergy);
    if (this.#energyHistory.length > this.#energyHistorySize) {
      this.#energyHistory.shift();
    }
    
    // Clear expired beat flag (beat lasts 50ms to ensure it's captured by main thread)
    if (this.#currentBeat && currentTime - this.#lastBeatTime > 0.05) {
      this.#currentBeat = false;
      this.#beatStrength = 0;
    }
    
    // Need enough history for comparison
    if (this.#energyHistory.length < this.#energyHistorySize) return;
    
    // Calculate average energy over recent history
    const avgEnergy = this.#energyHistory.reduce((sum, energy) => sum + energy, 0) / this.#energyHistory.length;
    
    // Calculate energy variance for adaptive sensitivity
    const variance = this.#energyHistory.reduce((sum, energy) => sum + Math.pow(energy - avgEnergy, 2), 0) / this.#energyHistory.length;
    this.#energyVariance = Math.sqrt(variance);
    
    // Track recent energy peaks for adaptive threshold
    if (currentEnergy > avgEnergy) {
      this.#recentEnergyPeaks.push(currentEnergy);
      if (this.#recentEnergyPeaks.length > 20) { // Keep last 20 peaks
        this.#recentEnergyPeaks.shift();
      }
    }
    
    // Adaptive threshold based on recent activity and variance
    let adaptiveMultiplier = 1.0;
    if (this.#energyVariance > 0 && avgEnergy > 0) {
      // Smart adaptive logic:
      // High variance = dynamic music = be more sensitive to relative changes
      // High energy + high variance = loud dynamic music = much more sensitive
      
      const normalizedVariance = Math.min(this.#energyVariance / 50, 1.0); // Cap variance impact
      const energyLevel = Math.min(avgEnergy / 30, 1.0); // Normalize energy level
      
      if (avgEnergy > 20) {
        // Loud music: be much more sensitive, focus on relative changes
        adaptiveMultiplier = Math.max(0.4, 0.8 - normalizedVariance * 0.3);
      } else if (normalizedVariance > 0.3) {
        // Dynamic music: moderately more sensitive
        adaptiveMultiplier = Math.max(0.7, 1.1 - normalizedVariance * 0.4);
      } else {
        // Quiet/steady music: standard sensitivity
        adaptiveMultiplier = 1.0 + normalizedVariance * 0.2;
      }
    }
    
    // Update adaptive threshold
    this.#adaptiveThreshold = this.#beatSensitivity * adaptiveMultiplier;
    
    // Also consider local peaks - if we haven't had a beat in a while, be more sensitive
    const timeSinceLastBeat = currentTime - this.#lastBeatTime;
    let timeBasedSensitivity = 1.0;
    if (timeSinceLastBeat > 0.3) { // If no beat for 300ms, get more sensitive
      timeBasedSensitivity = 1.0 + Math.min(0.4, (timeSinceLastBeat - 0.3) * 0.8); // Increase sensitivity up to 40%
    }
    
    // Final threshold: lower values = easier to trigger beats
    const finalThreshold = this.#adaptiveThreshold / timeBasedSensitivity;
    
    // Check if current energy is significantly higher than average
    const energyRatio = avgEnergy > 0 ? currentEnergy / avgEnergy : 0;
    
    // Debug logging much less frequently to reduce performance impact
    if (Math.floor(currentTime * 1) % 8 === 0 && this.#energyHistory.length >= this.#energyHistorySize) {
      // console.log(`🔍 Smart Adaptive Beat Detection:
      //   Current energy: ${currentEnergy.toFixed(4)}
      //   Average energy: ${avgEnergy.toFixed(4)}
      //   Energy variance: ${this.#energyVariance.toFixed(4)}
      //   Energy ratio: ${energyRatio.toFixed(4)}
      //   Base threshold: ${this.#beatSensitivity}
      //   Adaptive multiplier: ${adaptiveMultiplier.toFixed(3)}
      //   Time sensitivity boost: ${timeBasedSensitivity.toFixed(3)}
      //   Final threshold: ${finalThreshold.toFixed(3)}
      //   Time since last beat: ${timeSinceLastBeat.toFixed(4)}s
      //   Would trigger: ${energyRatio > finalThreshold && timeSinceLastBeat > this.#beatCooldown}`);
    }
    
    if (energyRatio > finalThreshold && timeSinceLastBeat > this.#beatCooldown) {
      this.#currentBeat = true;
      this.#beatStrength = Math.min(1.0, (energyRatio - finalThreshold) / 2.0); // 0-1 range
      this.#lastBeatTime = currentTime;
      // console.log(`🥁 SMART BEAT! Strength: ${this.#beatStrength.toFixed(4)}, Ratio: ${energyRatio.toFixed(4)}, Threshold: ${finalThreshold.toFixed(3)}`);
    }
  }

  // Send data back to the `bios`.
  #report(type, content) {
    this.port.postMessage({ type, content });
  }
}

registerProcessor("speaker-processor", SpeakerProcessor);

// Multi-tap reverb for richer room sound - EXTREME settings
class Reverb {
  constructor(sampleRate, delayTime, feedback, mix) {
    this.sampleRate = sampleRate;
    this.delayTime = delayTime;
    this.feedback = feedback;
    this.mix = mix;

    // Multiple delay taps for big hall reverb sound
    this.tapDelays = [
      Math.floor(delayTime * 0.23 * sampleRate),  // ~28ms - first reflection
      Math.floor(delayTime * 0.41 * sampleRate),  // ~49ms - early reflection
      Math.floor(delayTime * 0.67 * sampleRate),  // ~80ms - early reflection  
      Math.floor(delayTime * sampleRate),          // ~120ms - main delay
      Math.floor(delayTime * 1.43 * sampleRate),  // ~172ms - late reflection
      Math.floor(delayTime * 1.97 * sampleRate),  // ~236ms - reverb tail
      Math.floor(delayTime * 2.71 * sampleRate),  // ~325ms - long tail
      Math.floor(delayTime * 3.47 * sampleRate),  // ~416ms - very long tail
    ];
    
    // Tap gains (decreasing for natural decay, but still loud)
    this.tapGains = [0.9, 0.8, 0.7, 0.6, 0.5, 0.4, 0.3, 0.2];
    
    // Create delay buffers for each tap
    const maxDelay = Math.max(...this.tapDelays);
    this.delayBuffer = new Float32Array(maxDelay + 1);
    this.bufferIndex = 0;
    this.bufferSize = maxDelay + 1;
  }

  processSample(inputSample) {
    // Sum contributions from all delay taps
    let wetSample = 0;
    for (let i = 0; i < this.tapDelays.length; i++) {
      const readIndex = (this.bufferIndex - this.tapDelays[i] + this.bufferSize) % this.bufferSize;
      wetSample += this.delayBuffer[readIndex] * this.tapGains[i];
    }
    
    // Normalize wet signal
    wetSample *= 0.25;
    
    // ADDITIVE mix: keep dry at full volume, ADD wet reverb on top
    // mix controls how much reverb is added (0 = no reverb, 1 = full reverb added)
    let outputSample = inputSample + wetSample * this.mix;
    
    // Soft limiter to prevent clipping/peaking
    // Using tanh-style soft clip for musical compression
    if (outputSample > 0.95) {
      outputSample = 0.95 + 0.05 * Math.tanh((outputSample - 0.95) * 10);
    } else if (outputSample < -0.95) {
      outputSample = -0.95 + 0.05 * Math.tanh((outputSample + 0.95) * 10);
    }
    
    // Write input + feedback to buffer (more feedback = longer decay)
    this.delayBuffer[this.bufferIndex] = inputSample + wetSample * this.feedback;
    
    // Advance buffer index
    this.bufferIndex = (this.bufferIndex + 1) % this.bufferSize;
    
    return outputSample;
  }
}
