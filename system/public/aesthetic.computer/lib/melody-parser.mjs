import { gmVoiceNumber } from "./notepat-programs.mjs";
import { convertNotepatNotation } from "./notepat-convert.mjs";
import { voiceMoods, glyphName } from "./voice-moods.mjs";
// Melody Parser, 2025.6.28.05.20
// A shared melody parser for Aesthetic Computer that can parse melody strings
// and return structured note data. Used by both kidlisp.mjs and clock.mjs.

import { WAVE_TIMBRE, waveDistance } from "./sound/wave-timbre.mjs";

// 🎛️ What a `{…}` brace may name as a voice.
//
// One list, because there were two: the `{type:volume}` branch and the
// `{type}` branch each carried their own copy, and both had drifted behind
// `lib/sound/synth.mjs`. `harp` (Karplus-Strong) and `whistle` (the Cook/STK
// waveguide flute) render fine and notepat has offered them for a while, but
// a melody string asking for either was silently left on the previous voice —
// no error, just the wrong instrument.
//
// `composite` is deliberately absent: it is notepat's own five-oscillator
// stack, assembled in the piece, not a type `sound.synth()` knows. Naming it
// here would buy silence.
const MELODY_WAVE_TYPES = [
  "sine", "triangle", "sawtooth", "square", "harp", "whistle", "noise-white",
  // Parser modes rather than oscillators — sample playback, speech, and the
  // generator/bubble hooks.
  "sample", "stample", "say", "custom", "bubble",
];

// Shorthands the synth itself already accepts, normalized here so everything
// downstream (and every WAVE_TIMBRE lookup) sees one canonical spelling.
const MELODY_WAVE_ALIASES = {
  saw: "sawtooth",
  noise: "noise-white",
  pluck: "harp",
  guitar: "harp",
  string: "harp",
  flute: "whistle",
  ocarina: "whistle",
};

/** Canonical wave-type name for a brace token, or `null` if it names none. */
function normalizeWaveType(name) {
  // Bare {0} and {1} already control volume. {gm1} selects piano.
  const program = name === "1" ? null : gmVoiceNumber(name);
  if (program) return "gm" + program;
  const canonical = MELODY_WAVE_ALIASES[name] || name;
  return MELODY_WAVE_TYPES.includes(canonical) ? canonical : null;
}
//
// 🎵 NEW: Octave Persistence Feature!
// You can now write "5cdefg" instead of "5c5d5e5f5g" - the octave persists until changed.
// Examples:
//   5cdefg      -> 5C 5D 5E 5F 5G (octave 5 persists)  
//   4cd5ef6g    -> 4C 4D 5E 5F 6G (octave changes persist)
//   5d.d.edgf#- -> 5D 5D 5E 5D 5G 5F# (with rhythm)
// 
// 🎵 NEW: Relative Octave Modifiers!
// Use + and - for relative octave changes that accumulate:
// Examples:
//   c +c +c +c  -> 4C 5C 6C 7C (each + goes one octave higher)
//   c +d +e -f  -> 4C 5D 6E 5F (+ goes up, - goes down from current)
//   c +d 5e +f  -> 4C 5D 5E 6F (absolute octave resets the base)
//   ++c --d     -> 6C 2D (multiple modifiers for bigger jumps)
// 
// 🎵 NEW: Space-Based Parallel Tracks!
// Use spaces to separate groups for parallel playback:
// Examples:
//   ceg         -> Single track with 3 notes
//   ceg dfa     -> Two parallel tracks
//   ceg* dfa    -> First track with mutation, second without
//   ceg* dfa*   -> Both tracks with mutation
// 
// Character savings: 25-43% fewer characters for typical melodies!

/**
 * Parses a melody string into an array of note objects.
 * 
 * Supports multiple notations:
 * - Octave-first: 4c, 5g#, 6d
 * - Note-first: c4, g#5, d6
 * - Default octave (4): c, g#, d
 * - Octave persistence: 5cdefg (octave 5 persists until changed)
 * - Octave changes: 4cd5ef6g (octave changes persist)
 * - Relative octave modifiers: +c, -b, ++d, --a (relative to base octave)
 * 
 * Modifiers:
 * - Sharp: # (4c#)
 * - Flat: b (4db)
 * - Duration dots: . (shorter) .. (even shorter) ... (shortest) - STICKY: applies to following notes until changed
 * - Duration commas: , (longer) ,, (even longer) ,,, (longest) - STICKY: applies to following notes until changed
 * - Sonic extension: ' (longer sound) '' (even longer sound) ''' (longest sound) - extends note sound without affecting timeline
 * - Swing prefixes: [ (early/rushed) ] (late/laid back)
 * - Multiple swing: [[ (more early) ]]] (much later) - multiples the effect
 * - Swing timing: Each symbol = 1/16 beat offset (small, musical adjustments)
 * - Relative octave: + (one octave up) - (one octave down) ++ (two up) -- (two down)
 * - Struck mode: ^ (toggle between held and struck notes) - STICKY: applies to following notes until changed
 * - Waveform types: {sine} {sawtooth} {saw} {square} {triangle} {noise-white} {sample} {stample} {say} {custom} {bubble} - persists until changed
 * - Volume control: {0.5} (volume only) or {square:0.3} (type and volume) - persists until changed
 * - Hz shift: {100hz} {-50hz} {50hz&} (frequency shift in Hz, & for cumulative) - persists until changed
 * - Speech synthesis: "text" (quoted text for speech synthesis with random voice selection)
 * - Rests: _ (explicit rest) or standalone - (context dependent)
 * - Separators: spaces (ignored), | (measure bars, ignored), ~ (visual separators, ignored)
 * - Measure separators: | (ignored, visual only)
 * - Segment separators: ~ (ignored, visual only, preserves sticky state)
 * 
 * Duration modifier examples:
 *   c... defg    -> c is very short (1/8), d,e,f,g are also very short until changed
 *   c... d. efg  -> c is very short (1/8), d is short (1/2), e,f,g are short (1/2)
 *   c,, defg     -> c is very long (8.0), d,e,f,g are also very long until changed
 * 
 * Sonic extension examples:
 *   c.de'f       -> c short, d normal, e' long sound but normal timeline, f normal
 *   cde''f       -> c normal, d normal, e'' very long sound but normal timeline, f normal
 *   c'd'e'f      -> all notes have extended sound duration but keep normal timeline spacing
 * 
 * Struck mode examples:
 *   ^cdefg       -> All notes are struck (finite duration with natural decay)
 *   c^defg       -> c is held, d,e,f,g are struck  
 *   ^cd^efg      -> c,d are struck, e,f,g are held again
 * 
 * Speech synthesis examples:
 *   cde"hi"gab   -> Plays c, d, e, speaks "hi", then plays g, a, b
 *   "hello"defg  -> Speaks "hello", then plays d, e, f, g
 *   c"one"d"two" -> Plays c, speaks "one", plays d, speaks "two"
 * 
 * @param {string} melodyString - The melody string to parse
 * @param {number} [startingOctave=4] - The default octave to use if none specified
 * @returns {Array} Array of note objects with { note, octave, duration, sonicDuration?, waveType, volume, swing?, swingAmount?, struck?, toneShift? } properties
 */
export function parseMelody(melodyString, startingOctave = 4) {
  const notes = [];
  let i = 0;
  let currentOctave = startingOctave; // Use provided starting octave that persists across notes
  let baseOctave = startingOctave; // Base octave for relative modifiers
  let relativeOffset = 0; // Current relative offset from base octave
  let currentWaveType = "sine"; // Default waveform type that persists across notes
  let currentVolume = 0.8; // Default volume that persists across notes
  let currentToneShift = 0; // Default Hz shift that persists across notes
  let globalDurationModifier = null; // Sticky duration modifier (e.g., "..." or "," or null)
  let isStruck = false; // Sticky struck mode flag (when ^ is used)
  let currentStampleCode = null; // Painting code for stample loading (e.g., "abc123" from {#abc123})
  let currentSayText = null; // Speech text for {say} mode or {"text"} syntax

  // Helper function to apply sticky duration modifier if no local modifier is present
  function applyStickyDurationModifier(baseDuration, hasLocalModifier) {
    if (hasLocalModifier) {
      // Local modifier takes precedence, return as is
      return baseDuration;
    }
    
    if (!globalDurationModifier) {
      // No sticky modifier, return base duration
      return baseDuration;
    }
    
    // Apply sticky duration modifier
    if (globalDurationModifier.startsWith('.')) {
      const dots = globalDurationModifier.length;
      return 2 / Math.pow(2, dots); // Divide by powers of 2
    } else if (globalDurationModifier.startsWith(',')) {
      const commas = globalDurationModifier.length;
      return 2 * Math.pow(2, commas); // Multiply by powers of 2
    }
    
    return baseDuration;
  }
  
  while (i < melodyString.length) {
    let char = melodyString[i];
    
    // Handle quoted text for speech synthesis
    if (char === '"') {
      // Find the closing quote
      let quotedText = '';
      let quoteStartIndex = i;
      i++; // Move past opening quote
      
      while (i < melodyString.length && melodyString[i] !== '"') {
        quotedText += melodyString[i];
        i++;
      }
      
      if (i < melodyString.length && melodyString[i] === '"') {
        // Found closing quote, create a speech note
        const speechNote = {
          note: "speech",
          text: quotedText,
          octave: currentOctave,
          duration: 2, // Default duration for speech
          waveType: currentWaveType,
          volume: currentVolume,
          struck: isStruck,
          toneShift: currentToneShift,
          stampleCode: currentStampleCode,
          sayText: currentSayText,
          isSpeech: true
        };
        
        notes.push(speechNote);
        i++; // Move past closing quote
        continue;
      } else {
        // No closing quote found, treat as regular character
        i = quoteStartIndex; // Reset position
      }
    }
    
    // Handle waveform type, volume, and Hz shift syntax {sine}, {sawtooth}, {square:0.5}, {0.3}, {100hz}, {-50hz}
    if (char === '{') {
      const endBrace = melodyString.indexOf('}', i);
      if (endBrace !== -1) {
        const content = melodyString.substring(i + 1, endBrace);
        const contentLower = content.toLowerCase();
        
        // Check for say/speech syntax - support multiple quote styles for URL compatibility
        // {"hello"} or {'hello'} or {`hello`} or {"hello":0.5}
        const quoteChar = content[0];
        const isQuoted = (quoteChar === '"' || quoteChar === "'" || quoteChar === '`') && content.includes(quoteChar, 1);
        
        if (isQuoted) {
          // Parse speech text with any quote style
          const closingQuote = content.indexOf(quoteChar, 1);
          const speechText = content.slice(1, closingQuote);
          const afterQuote = content.slice(closingQuote + 1);
          
          if (afterQuote.startsWith(':')) {
            const volume = parseFloat(afterQuote.slice(1));
            if (!isNaN(volume) && volume >= 0 && volume <= 1) {
              currentVolume = volume;
            }
          }
          
          // Set waveType to say and store the speech text
          // This makes subsequent notes play the speech at their pitch
          currentWaveType = 'say';
          currentSayText = speechText;
          console.log(`🗣️ Parsed {say}: "${speechText}" - following notes will play speech at note pitch`);
        }
        // Check for painting code syntax like {#abc123} or {#abc123:0.5}
        else if (content.startsWith('#')) {
          // Parse painting code reference for stample loading
          const colonIndex = content.indexOf(':');
          let paintingCode, volumeStr;
          
          if (colonIndex !== -1) {
            paintingCode = content.slice(1, colonIndex); // Remove # prefix
            volumeStr = content.slice(colonIndex + 1);
            const volume = parseFloat(volumeStr);
            if (!isNaN(volume) && volume >= 0 && volume <= 1) {
              currentVolume = volume;
            }
          } else {
            paintingCode = content.slice(1); // Remove # prefix
          }
          
          // Set waveType to stample and store the painting code
          currentWaveType = 'stample';
          currentStampleCode = paintingCode;
          currentSayText = null; // Clear say text when switching
          console.log(`🎵 Parsed painting code stample: #${paintingCode}${volumeStr ? `:${volumeStr}` : ''}`);
        }
        else if (contentLower.startsWith('sing:')) {
          const [, glyph, mood = 'plain', ...extra] = contentLower.split(':');
          if (glyphName(glyph) && Object.hasOwn(voiceMoods, mood) && !extra.length) {
            currentWaveType = `sing:${glyph.toUpperCase()}:${mood}`;
            currentStampleCode = null;
            currentSayText = null;
          }
        }
        // Check for Hz shift syntax like {100hz} or {-50hz} or {50hz&} for cumulative
        else if (contentLower.endsWith('hz&') || contentLower.endsWith('hz')) {
          const isCumulative = contentLower.endsWith('hz&');
          const hzPart = isCumulative ? contentLower.slice(0, -3) : contentLower.slice(0, -2);
          const hzValue = parseFloat(hzPart);
          
          if (!isNaN(hzValue)) {
            if (isCumulative) {
              // Store the cumulative step value for later use in the clock
              currentToneShift = { value: hzValue, cumulative: true, step: hzValue };
              console.log(`🎵 Parsed cumulative Hz shift: ${hzValue}Hz&`);
            } else {
              currentToneShift = hzValue;
              console.log(`🎵 Parsed Hz shift: ${hzValue}Hz`);
            }
          } else {
            console.log(`🎵 PARSER ERROR: Failed to parse Hz value: {${content}}`);
          }
        }
        // Check for type:volume syntax like {square:0.5} or {saw:0.3}
        else if (contentLower.includes(':')) {
          const [waveType, volumeStr] = contentLower.split(':');
          const normalizedWaveType = normalizeWaveType(waveType);
          if (normalizedWaveType) {
            currentWaveType = normalizedWaveType;
            currentStampleCode = null; // Clear stample code when switching to explicit waveform
            if (normalizedWaveType !== 'say') currentSayText = null; // Clear say text when switching away from say
          }
          const volume = parseFloat(volumeStr);
          if (!isNaN(volume) && volume >= 0 && volume <= 1) {
            currentVolume = volume;
          }
        }
        // Check for volume-only syntax like {0.5}
        else if (/^\d*\.?\d+$/.test(contentLower) && !normalizeWaveType(contentLower)) {
          const volume = parseFloat(contentLower);
          if (!isNaN(volume) && volume >= 0 && volume <= 1) {
            currentVolume = volume;
          }
        }
        // Check for waveform-only syntax like {sine} or {saw} or {say}
        else if (normalizeWaveType(contentLower)) {
          currentWaveType = normalizeWaveType(contentLower);
          // Clear stample code when switching to default stample or other waveforms
          if (currentWaveType !== 'stample' && currentWaveType !== 'sample') {
            currentStampleCode = null;
          }
          // Clear say text when switching away from say
          if (currentWaveType !== 'say') {
            currentSayText = null;
          }
        }
        
        i = endBrace + 1;
        continue; // Skip to next character after processing waveform/volume/toneShift
      }
      // If not a valid syntax, just skip the character
      i++;
      continue;
    }
    
    // Handle struck note toggle (^)
    if (char === '^') {
      isStruck = !isStruck; // Toggle struck mode
      i++;
      continue;
    }
    
    // Handle octave-first notation (4c, 5g#, etc) or standalone octave changes
    if (/[0-9]/.test(char)) {
      const octave = parseInt(char);
      currentOctave = octave; // Update persistent octave
      baseOctave = octave; // Set as new base octave for relative modifiers
      relativeOffset = 0; // Reset relative offset when absolute octave is specified
      i++;
      
      if (i < melodyString.length) {
        const noteChar = melodyString[i].toLowerCase();
        if (/[a-g]/.test(noteChar)) {
          let note = noteChar;
          i++;
          
          // Check for sharp or flat modifiers
          if (i < melodyString.length) {
            const nextChar = melodyString[i];
            if (nextChar === 's' || nextChar === '#') {
              note += 's'; // Convert both 's' and '#' to s internally
              i++;
            } else if (nextChar === 'b' && i + 1 < melodyString.length && !/[a-g]/i.test(melodyString[i + 1])) {
              // Only treat 'b' as flat if it's not followed by another note letter
              note += 'b';
              i++;
            }
          }
          
          // Check for sonic extension modifier (') before duration modifiers
          let sonicExtension = 0;
          if (i < melodyString.length && melodyString[i] === "'") {
            while (i < melodyString.length && melodyString[i] === "'") {
              sonicExtension++;
              i++;
            }
          }
          
          // Default duration is 2 (half note = 1 second with default 500ms baseTempo)
          let duration = 2;
          let sonicDuration = duration; // Start with timeline duration
          let hasLocalModifier = false;
          
          // Check for duration modifiers using dots or dashes (optional)
          if (i < melodyString.length) {
            const nextChar = melodyString[i];
            // Use dots for divisions: no dots = quarter, . = eighth, .. = sixteenth, ... = thirty-second, etc.
            if (nextChar === '.') {
              hasLocalModifier = true;
              let dots = 0;
              while (i < melodyString.length && melodyString[i] === '.') {
                dots++;
                i++;
              }
              // Dots divide the default duration: . = default/2, .. = default/4, ... = default/8, etc.
              duration = 2 / Math.pow(2, dots);
              // Make this duration modifier sticky for subsequent notes
              globalDurationModifier = '.'.repeat(dots);
            }
            // Use commas for longer notes: , = half, ,, = whole, ,,, = double whole, etc.
            else if (nextChar === ',') {
              hasLocalModifier = true;
              let commas = 0;
              while (i < melodyString.length && melodyString[i] === ',') {
                commas++;
                i++;
              }
              // , = double (4.0), ,, = quadruple (8.0), ,,, = octuple (16.0), etc.
              duration = 2 * Math.pow(2, commas);
              // Make this duration modifier sticky for subsequent notes
              globalDurationModifier = ','.repeat(commas);
            }
          }
          
          // Apply sticky duration modifier if no local modifier was found
          if (!hasLocalModifier) {
            duration = applyStickyDurationModifier(duration, false);
          }
          
          // Apply sonic extension if present
          if (sonicExtension > 0) {
            // Each apostrophe doubles the sonic duration: ' = 2x, '' = 4x, ''' = 8x
            sonicDuration = duration * Math.pow(2, sonicExtension);
          } else {
            sonicDuration = duration; // No extension, sonic matches timeline
          }
          
          const noteObj = { 
            note, 
            octave: currentOctave, 
            duration, 
            waveType: currentWaveType, 
            volume: currentVolume, 
            struck: isStruck, 
            toneShift: currentToneShift,
            stampleCode: currentStampleCode,
            sayText: currentSayText // Speech text for {say} waveform type
          };
          
          // Only add sonicDuration if it's different from duration
          if (sonicDuration !== duration) {
            noteObj.sonicDuration = sonicDuration;
          }
          
          notes.push(noteObj);
        } else {
          // Just an octave change without a note - currentOctave is already updated
          // This allows for patterns like "5defg" or "4c5d6e" where octave persists
        }
      }
    }
    // Handle swing prefixes ([ for early, ] for late) with multiple counts
    else if (char === '[' || char === ']') {
      const swingType = char; // '[' or ']'
      let swingCount = 0;
      
      // Count consecutive swing symbols
      while (i < melodyString.length && melodyString[i] === swingType) {
        swingCount++;
        i++;
      }
      
      // Now parse the note that follows
      if (i < melodyString.length) {
        const noteChar = melodyString[i].toLowerCase();
        if (/[a-g]/.test(noteChar)) {
          let note = noteChar;
          i++;
          
          // Check for sharp or flat modifiers
          if (i < melodyString.length) {
            const nextChar = melodyString[i];
            if (nextChar === '#') {
              note += 's'; // Convert # to s internally
              i++;
            } else if (nextChar === 'b' && i + 1 < melodyString.length && !/[a-g]/i.test(melodyString[i + 1])) {
              // Only treat 'b' as flat if it's not followed by another note letter
              note += 'b';
              i++;
            }
          }
          
          // Check for sonic extension modifier (') before duration modifiers
          let sonicExtension = 0;
          if (i < melodyString.length && melodyString[i] === "'") {
            while (i < melodyString.length && melodyString[i] === "'") {
              sonicExtension++;
              i++;
            }
          }

          let octave = currentOctave; // Use persistent octave
          
          // Default duration is 2 (half note = 1 second with default 500ms baseTempo) with swing timing
          let duration = 2;
          let sonicDuration = duration; // Start with timeline duration
          let swing = swingType === '[' ? 'early' : 'late'; // early or late
          let swingAmount = swingCount; // How many symbols (1, 2, 3, etc.)
          let hasLocalModifier = false;
          
          // Check for duration modifiers using dots or dashes (optional)
          if (i < melodyString.length) {
            const nextChar = melodyString[i];
            // Use dots for divisions: no dots = quarter, . = eighth, .. = sixteenth, ... = thirty-second, etc.
            if (nextChar === '.') {
              hasLocalModifier = true;
              let dots = 0;
              while (i < melodyString.length && melodyString[i] === '.') {
                dots++;
                i++;
              }
              // Dots divide the default duration: . = default/2, .. = default/4, ... = default/8, etc.
              duration = 2 / Math.pow(2, dots);
            }
            // Use commas for longer notes: , = half, ,, = whole, ,,, = double whole, etc.
            else if (nextChar === ',') {
              hasLocalModifier = true;
              let commas = 0;
              while (i < melodyString.length && melodyString[i] === ',') {
                commas++;
                i++;
              }
              // , = double (4.0), ,, = quadruple (8.0), ,,, = octuple (16.0), etc.
              duration = 2 * Math.pow(2, commas);
            }
          }
          
          // Apply global duration modifier if no local modifier was found
          if (!hasLocalModifier) {
            duration = applyStickyDurationModifier(duration, false);
          }
          
          // Apply sonic extension if present
          if (sonicExtension > 0) {
            // Each apostrophe doubles the sonic duration: ' = 2x, '' = 4x, ''' = 8x
            sonicDuration = duration * Math.pow(2, sonicExtension);
          } else {
            sonicDuration = duration; // No extension, sonic matches timeline
          }
          
          const noteObj = { 
            note, 
            octave, 
            duration, 
            swing, 
            swingAmount, 
            waveType: currentWaveType, 
            volume: currentVolume, 
            struck: isStruck, 
            toneShift: currentToneShift,
            stampleCode: currentStampleCode,
            sayText: currentSayText 
          };
          
          // Only add sonicDuration if it's different from duration
          if (sonicDuration !== duration) {
            noteObj.sonicDuration = sonicDuration;
          }
          
          notes.push(noteObj);
        }
      }
    }
    // Handle note-first notation (c4, d#5, etc) or relative octave modifiers (+c, -b, ++d)
    else if (/[a-g+-]/.test(char.toLowerCase())) {
      let relativeModifier = '';
      
      // Check for relative octave modifiers at the start
      if (char === '+' || char === '-') {
        relativeModifier = char;
        i++;
        
        // Handle multiple modifiers (++, --, etc.)
        while (i < melodyString.length && melodyString[i] === char) {
          relativeModifier += char;
          i++;
        }
        
        // Now we should have a note
        if (i >= melodyString.length || !/[a-g]/.test(melodyString[i].toLowerCase())) {
          // No note following the modifier - for '-', this might be a standalone dash for rest
          if (char === '-') {
            // Handle as standalone rest dash - use comma logic now
            let commas = relativeModifier.length;
            let duration = 2 * Math.pow(2, commas); // - = half (2.0), -- = whole (4.0), etc.
            notes.push({ note: 'rest', octave: currentOctave, duration, waveType: currentWaveType, volume: currentVolume, struck: isStruck, toneShift: currentToneShift, stampleCode: currentStampleCode, sayText: currentSayText });
            continue;
          } else {
            // Invalid syntax, skip
            continue;
          }
        }
        
        char = melodyString[i];
      }
      
      let note = char.toLowerCase();
      i++;
      
      // Check for sharp or flat modifiers
      if (i < melodyString.length) {
        const nextChar = melodyString[i];
        if (nextChar === '#') {
          note += 's'; // Convert # to s internally
          i++;
        } else if (nextChar === 'b' && i + 1 < melodyString.length && !/[a-g]/i.test(melodyString[i + 1])) {
          // Only treat 'b' as flat if it's not followed by another note letter
          note += 'b';
          i++;
        }
      }
      
      // Check for sonic extension modifier (') before duration modifiers
      let sonicExtension = 0;
      if (i < melodyString.length && melodyString[i] === "'") {
        while (i < melodyString.length && melodyString[i] === "'") {
          sonicExtension++;
          i++;
        }
      }
      
      // For octave persistence, don't check for octave after note
      // The octave should be specified before the note (octave-first)
      // This allows patterns like 5cdefg to work correctly
      let octave;
      
      // Handle relative octave modifiers
      if (relativeModifier) {
        let modifierOffset = 0;
        
        if (relativeModifier.startsWith('+')) {
          modifierOffset = relativeModifier.length; // +1 for +, +2 for ++, etc.
          relativeOffset += modifierOffset; // Accumulate the offset
        } else if (relativeModifier.startsWith('-')) {
          modifierOffset = -relativeModifier.length; // -1 for -, -2 for --, etc.
          relativeOffset += modifierOffset; // Accumulate the offset
        }
        
        octave = baseOctave + relativeOffset;
        currentOctave = octave; // Update persistent octave to the new level
      } else {
        octave = currentOctave; // Use persistent octave
      }
      
      // Default duration is 2 (half note = 1 second with default 500ms baseTempo)
      let duration = 2;
      let sonicDuration = duration; // Start with timeline duration
      // No swing for normal notes
      let hasLocalModifier = false;
      
      // Check for duration modifiers using dots or dashes (optional)
      if (i < melodyString.length) {
        const nextChar = melodyString[i];
        // Use dots for divisions: no dots = quarter, . = eighth, .. = sixteenth, ... = default/8, etc.
        if (nextChar === '.') {
          hasLocalModifier = true;
          let dots = 0;
          while (i < melodyString.length && melodyString[i] === '.') {
            dots++;
            i++;
          }
          // Dots divide the default duration: . = default/2, .. = default/4, ... = default/8, etc.
          duration = 2 / Math.pow(2, dots);
          // Make this duration modifier sticky for subsequent notes
          globalDurationModifier = '.'.repeat(dots);
        }
        // Use commas for longer notes: , = half, ,, = whole, ,,, = double whole, etc.
        else if (nextChar === ',') {
          hasLocalModifier = true;
          let commas = 0;
          while (i < melodyString.length && melodyString[i] === ',') {
            commas++;
            i++;
          }
          // , = double (4.0), ,, = quadruple (8.0), ,,, = octuple (16.0), etc.
          duration = 2 * Math.pow(2, commas);
          // Make this duration modifier sticky for subsequent notes
          globalDurationModifier = ','.repeat(commas);
        }
      }
      
      // Apply sticky duration modifier if no local modifier was found
      if (!hasLocalModifier) {
        duration = applyStickyDurationModifier(duration, false);
      }
      
      // Apply sonic extension if present
      if (sonicExtension > 0) {
        // Each apostrophe doubles the sonic duration: ' = 2x, '' = 4x, ''' = 8x
        sonicDuration = duration * Math.pow(2, sonicExtension);
      } else {
        sonicDuration = duration; // No extension, sonic matches timeline
      }
      
      const noteObj = { 
        note, 
        octave, 
        duration, 
        waveType: currentWaveType, 
        volume: currentVolume, 
        struck: isStruck, 
        toneShift: currentToneShift,
        stampleCode: currentStampleCode,
        sayText: currentSayText 
      };
      
      // Only add sonicDuration if it's different from duration
      if (sonicDuration !== duration) {
        noteObj.sonicDuration = sonicDuration;
      }
      
      notes.push(noteObj);
    }
    // Handle rests (only _ and explicit standalone -, not spaces which are separators)
    else if (char === '_') {
      let duration = 2; // Use same default as notes
      let hasLocalModifier = false;
      i++;
      
      // Check for duration modifiers using dots or commas on rests (consistent with notes)
      if (i < melodyString.length) {
        const nextChar = melodyString[i];
        // Use dots for divisions: . = default/2, .. = default/4, ... = default/8, etc.
        if (nextChar === '.') {
          hasLocalModifier = true;
          let dots = 0;
          while (i < melodyString.length && melodyString[i] === '.') {
            dots++;
            i++;
          }
          // Dots divide the default duration: . = default/2, .. = default/4, ... = default/8, etc.
          duration = 2 / Math.pow(2, dots);
          // Make this duration modifier sticky for subsequent notes
          globalDurationModifier = '.'.repeat(dots);
        }
        // Use commas for longer rests: , = double, ,, = quadruple, ,,, = octuple, etc.
        else if (nextChar === ',') {
          hasLocalModifier = true;
          let commas = 0;
          while (i < melodyString.length && melodyString[i] === ',') {
            commas++;
            i++;
          }
          // Commas multiply the default duration: , = default*2, ,, = default*4, ,,, = default*8, etc.
          duration = 2 * Math.pow(2, commas);
          // Make this duration modifier sticky for subsequent notes
          globalDurationModifier = ','.repeat(commas);
        }
      }
      
      // Apply sticky duration modifier if no local modifier was found
      if (!hasLocalModifier) {
        duration = applyStickyDurationModifier(duration, false);
      }
      
      notes.push({ note: 'rest', octave: currentOctave, duration, waveType: currentWaveType, volume: currentVolume, struck: isStruck, toneShift: currentToneShift, stampleCode: currentStampleCode, sayText: currentSayText });
    }
    // Handle spaces as separators (ignore them, don't treat as rests)
    else if (char === ' ') {
      i++; // Skip spaces - they're just separators
    }
    // Handle standalone duration dashes (not preceded by a note - these become rests)
    else if (char === '-') {
      // Check if this is a standalone rest dash or part of a sequence
      let dashes = 0;
      let tempI = i;
      while (tempI < melodyString.length && melodyString[tempI] === '-') {
        dashes++;
        tempI++;
      }
      
      // Treat standalone dashes as comma logic: - = 2*2=4, -- = 2*4=8, etc.
      let duration = 2 * Math.pow(2, dashes);
      i = tempI; // Move index past all the dashes
      
      notes.push({ note: 'rest', octave: currentOctave, duration, waveType: currentWaveType, volume: currentVolume, struck: isStruck, toneShift: currentToneShift, stampleCode: currentStampleCode, sayText: currentSayText });
    }
    // Handle measure separators (optional, for readability)
    else if (char === '|') {
      // Measure bars are just visual separators, skip them
      i++;
    }
    // Handle tilde separators (~) - preserve sticky state across segments
    else if (char === '~') {
      // Tilde characters are visual separators, skip them while preserving sticky state
      // Sticky values like currentWaveType, currentVolume, etc. are preserved
      i++;
    } else {
      // Unknown character - skip it while preserving sticky state
      i++;
    }
  }
  
  return notes;
}

/**
 * Converts a note and octave to the tone format expected by the Aesthetic Computer synth.
 * 
 * @param {string} note - The note name (c, c#, d, etc.)
 * @param {number} octave - The octave number (4 = middle octave)
 * @returns {string} The tone string in the format expected by the synth (e.g., "4C", "5G#")
 */
export function noteToTone(note, octave = 4) {
  // Handle both simple notes and notes with octave/modifiers
  const noteMap = {
    'c': 'C',
    'cs': 'C#',
    'c#': 'C#',
    'db': 'C#',
    'd': 'D',
    'ds': 'D#',
    'd#': 'D#',
    'eb': 'D#',
    'e': 'E',
    'f': 'F',
    'fs': 'F#',
    'f#': 'F#',
    'gb': 'F#',
    'g': 'G',
    'gs': 'G#',
    'g#': 'G#',
    'ab': 'G#',
    'a': 'A',
    'as': 'A#',
    'a#': 'A#',
    'bb': 'A#',
    'b': 'B'
  };
  
  const normalizedNote = note.toLowerCase();
  const baseNote = noteMap[normalizedNote] || 'C';
  
  // Use specified octave, or default to 4
  const finalOctave = octave !== null ? octave : 4;
  
  return `${finalOctave}${baseNote}`;
}

/**
 * Extracts just the note names from a parsed melody, suitable for simple note sequences.
 * Rests are converted to a default note or skipped based on options.
 * 
 * @param {Array} parsedMelody - Array of note objects from parseMelody()
 * @param {Object} options - Options for extraction
 * @param {boolean} options.skipRests - Whether to skip rests (default: true)
 * @param {string} options.restNote - Note to use for rests if not skipping (default: 'G')
 * @returns {Array} Array of note strings
 */
export function extractNoteNames(parsedMelody, options = {}) {
  const { skipRests = true, restNote = 'G' } = options;
  
  return parsedMelody
    .filter(noteData => !skipRests || noteData.note !== 'rest')
    .map(noteData => noteData.note === 'rest' ? restNote : noteData.note);
}

/**
 * Extracts tone strings from a parsed melody, suitable for direct use with the synth.
 * 
 * @param {Array} parsedMelody - Array of note objects from parseMelody()
 * @param {Object} options - Options for extraction
 * @param {boolean} options.skipRests - Whether to skip rests (default: true)
 * @param {string} options.restTone - Tone to use for rests if not skipping (default: '4G')
 * @returns {Array} Array of tone strings
 */
export function extractTones(parsedMelody, options = {}) {
  const { skipRests = true, restTone = '4G' } = options;
  
  return parsedMelody
    .filter(noteData => !skipRests || noteData.note !== 'rest')
    .map(noteData => noteData.note === 'rest' ? restTone : noteToTone(noteData.note, noteData.octave));
}

/**
 * Parses a melody string that may contain simultaneous tracks separated by spaces.
 * 
 * Examples:
 * - "ceg" - Single track with 3 notes
 * - "ceg dfa" - Two simultaneous tracks (parallel)
 * - "5cdefg 4gfedc" - Two simultaneous melodic lines
 * - "ceg* dfa" - First track with mutation, second without
 * - "ceg* dfa*" - Both tracks with mutation
 * - "xceg dfa" - First track disabled (x prefix), only second plays
 * 
 * @param {string} melodyString - The melody string with space-separated groups
 * @param {number} [startingOctave=4] - The default octave to use if none specified
 * @returns {Object} Object with { tracks: Array[], isSingleTrack: boolean }
 */
export function parseSimultaneousMelody(melodyString, startingOctave = 4) {
  // Extract any global waveform types that appear at the beginning
  let globalWaveType = "sine"; // Default
  let processedMelodyString = melodyString.trim();
  
  // Find waveform types at the beginning of the string
  const waveMatch = /^\{([^{}:]+)(?::(0?\.\d+|0|1(?:\.0+)?))?\}/.exec(processedMelodyString);
  const leadingVoice = waveMatch && normalizeWaveType(waveMatch[1].toLowerCase());
  if (leadingVoice) {
    globalWaveType = leadingVoice + (waveMatch[2] ? ":" + waveMatch[2] : "");
    processedMelodyString = processedMelodyString.substring(waveMatch[0].length).trim();
  }

  // Split the melody string by whitespace to get individual groups
  // BUT don't split on spaces inside {} braces (e.g., {"hello world"}ceg stays as one group)
  const groups = [];
  let currentGroup = '';
  let braceDepth = 0;
  
  for (let i = 0; i < processedMelodyString.length; i++) {
    const char = processedMelodyString[i];
    
    if (char === '{') {
      braceDepth++;
      currentGroup += char;
    } else if (char === '}') {
      braceDepth--;
      currentGroup += char;
    } else if (/\s/.test(char) && braceDepth === 0) {
      // Space outside braces - group boundary
      if (currentGroup.length > 0) {
        groups.push(currentGroup);
        currentGroup = '';
      }
    } else {
      currentGroup += char;
    }
  }
  // Push final group
  if (currentGroup.length > 0) {
    groups.push(currentGroup);
  }
  
  console.log("🎵 MELODY PARSER: Splitting melody into groups:", { 
    original: processedMelodyString, 
    groups: groups,
    groupCount: groups.length 
  });
  
  // If no groups or only one group, treat as single track
  if (groups.length <= 1) {
    const singleGroup = groups[0] || '';
    
    // Check for * anywhere in the string (support multiple * markers for mutation zones)
    const asteriskIndices = [];
    for (let i = 0; i < singleGroup.length; i++) {
      if (singleGroup[i] === '*') {
        asteriskIndices.push(i);
      }
    }
    const hasMutation = asteriskIndices.length > 0;
    let contentForParsing = singleGroup;
    let mutationTriggerPositions = [];
    
    if (hasMutation) {
      // Remove all * characters from the content to parse
      contentForParsing = singleGroup.replace(/\*/g, '');
      
      // Calculate the positions in the parsed notes where mutations should trigger
      // For each *, count actual note characters before it in the processed string
      mutationTriggerPositions = asteriskIndices.map(asteriskIndex => {
        let noteCount = 0;
        for (let i = 0; i < asteriskIndex; i++) {
          const char = singleGroup[i];
          // Count note letters, rests, and skip over waveform/duration modifiers
          if (char === '{') {
            // Skip over entire {waveform} or {duration} block
            while (i < singleGroup.length && singleGroup[i] !== '}') {
              i++;
            }
            if (i < singleGroup.length && singleGroup[i] === '}') {
              i++; // Skip the closing brace
            }
            i--; // Adjust for the loop increment
          } else if (/[a-g_-]/.test(char) || 
              (char.match(/[0-9]/) && i + 1 < singleGroup.length && /[a-g]/.test(singleGroup[i + 1]))) {
            noteCount++;
          }
        }
        return noteCount;
      });
    }
    
    // Apply global wave type to the single track if one was specified
    const contentWithGlobalWave = globalWaveType === "sine" ? contentForParsing : `{${globalWaveType}}${contentForParsing}`;
    
    const parsedTrack = parseMelody(contentWithGlobalWave, startingOctave);
    
    // Add mutation flag to the single track if * was present
    if (hasMutation) {
      parsedTrack.hasMutation = true;
      parsedTrack.originalContent = contentForParsing;
      parsedTrack.mutationCount = 0;
      parsedTrack.mutationTriggerPositions = mutationTriggerPositions; // Array of positions where mutations should trigger
      parsedTrack.currentMutationZone = 0; // Track which mutation zone we're currently in
      parsedTrack.mutationType = 'within-group'; // Notes to the left of asterisks
      
      // Only set legacy single position for backward compatibility if we have exactly one trigger
      // This prevents conflicts between multiple zones and legacy systems
      if (mutationTriggerPositions.length === 1) {
        parsedTrack.mutationTriggerPosition = mutationTriggerPositions[0];
      }
    }
    
    return {
      tracks: [parsedTrack],
      isSingleTrack: true,
      type: 'single'
    };
  }
  
  // Multiple groups - create parallel tracks
  const parallelTracks = groups.map((groupContent, index) => {
    // Check if group starts with 'x' to disable it
    const isDisabled = groupContent.startsWith('x');
    let processingContent = isDisabled ? groupContent.slice(1) : groupContent; // Remove 'x' if present
    
    // Handle asterisks within the group content
    let contentForParsing = processingContent;
    let mutationTriggerPositions = [];
    let hasMutation = false;
    
    // Find asterisks within this group and create mutation zones
    const asteriskIndices = [];
    for (let i = 0; i < processingContent.length; i++) {
      if (processingContent[i] === '*') {
        asteriskIndices.push(i);
      }
    }
    
    if (asteriskIndices.length > 0) {
      hasMutation = true;
      // Remove asterisks from content for parsing
      contentForParsing = processingContent.replace(/\*/g, '');
      
      // Calculate mutation trigger positions (notes to the left of each asterisk)
      mutationTriggerPositions = asteriskIndices.map(asteriskIndex => {
        let noteCount = 0;
        for (let i = 0; i < asteriskIndex; i++) {
          const char = processingContent[i];
          // Count note letters, rests, and skip over waveform/duration modifiers
          if (char === '{') {
            // Skip over entire {waveform} or {duration} block
            while (i < processingContent.length && processingContent[i] !== '}') {
              i++;
            }
            if (i < processingContent.length && processingContent[i] === '}') {
              i++; // Skip the closing brace
            }
            i--; // Adjust for the loop increment
          } else if (/[a-g_-]/.test(char) || 
              (char.match(/[0-9]/) && i + 1 < processingContent.length && /[a-g]/.test(processingContent[i + 1]))) {
            noteCount++;
          }
        }
        return noteCount;
      });
    }
    
    // Prepend the global wave type to each group if it doesn't have its own
    const contentWithGlobalWave = globalWaveType === "sine" ? contentForParsing : `{${globalWaveType}}${contentForParsing}`;
    
    const parsedTrack = parseMelody(contentWithGlobalWave, startingOctave);
    
    // Add disabled flag to the track
    parsedTrack.isDisabled = isDisabled;
    
    // Add mutation flag to the track
    parsedTrack.hasMutation = hasMutation;
    if (parsedTrack.hasMutation) {
      // Store the original track content for mutation reference
      parsedTrack.originalContent = contentForParsing;
      parsedTrack.mutationCount = 0; // Track how many times we've mutated
      
      // Set up mutation zones for asterisks within groups
      if (mutationTriggerPositions.length > 0) {
        parsedTrack.mutationTriggerPositions = mutationTriggerPositions;
        parsedTrack.currentMutationZone = 0;
        parsedTrack.mutationType = 'within-group'; // Notes to the left of asterisks
        
        // Legacy compatibility
        if (mutationTriggerPositions.length === 1) {
          parsedTrack.mutationTriggerPosition = mutationTriggerPositions[0];
        }
      }
    }
    
    return parsedTrack;
  });
  
  // Filter out disabled tracks (x prefix syntax)
  const enabledTracks = parallelTracks.filter(track => !track.isDisabled);
  
  return {
    tracks: enabledTracks,
    isSingleTrack: false,
    type: 'parallel',
    trackCount: enabledTracks.length,
    maxLength: Math.max(...enabledTracks.map(track => track.length))
  };
}

/**
 * Parses a melody string with sequential sections using > as a separator.
 * Each section can contain parallel tracks (space-separated).
 * 
 * Syntax:
 * - "ceg dfa > abc def" - Two sections that alternate
 * - "ceg 3> abc 2> def" - Loop counts: section 1 plays 3x, section 2 plays 2x, section 3 plays 1x
 * - "ceg fab > aba bag" - First two tracks play, then second two tracks play
 * 
 * @param {string} melodyString - The melody string with > separators for sections
 * @param {number} [startingOctave=4] - The default octave to use if none specified
 * @returns {Object} Object with { type: 'sequential', sequences: Array[], currentSequence: 0 } or falls back to parseSimultaneousMelody result
 */
export function parseSequentialMelody(melodyString, startingOctave = 4) {
  // Check if there are any > separators (sequence advancement)
  // Pattern: optional number followed by >
  // Make sure we don't match inside {} braces (like {50hz>} which doesn't exist but just in case)
  
  // First, check if there's a > outside of braces
  let hasSequenceSeparator = false;
  let braceDepth = 0;
  for (let i = 0; i < melodyString.length; i++) {
    const char = melodyString[i];
    if (char === '{') braceDepth++;
    else if (char === '}') braceDepth--;
    else if (char === '>' && braceDepth === 0) {
      hasSequenceSeparator = true;
      break;
    }
  }
  
  // If no sequence separator, fall back to regular parsing
  if (!hasSequenceSeparator) {
    return parseSimultaneousMelody(melodyString, startingOctave);
  }
  
  // Split by sequence separator pattern: optional digits followed by >
  // e.g., "ceg 3> abc 2> def" -> ["ceg ", "3", "abc ", "2", "def"]
  const sequencePattern = /(\d*)>/g;
  const parts = melodyString.split(sequencePattern);
  
  const sequences = [];
  let currentLoopCount = 1;
  
  for (let i = 0; i < parts.length; i++) {
    const part = parts[i];
    
    // Skip empty parts
    if (!part || part.trim().length === 0) continue;
    
    // Check if this part is a loop count (just digits)
    if (/^\d+$/.test(part)) {
      currentLoopCount = parseInt(part, 10) || 1;
      continue;
    }
    
    // This is a melody segment - parse it as parallel tracks
    const segmentContent = part.trim();
    if (segmentContent.length === 0) continue;
    
    const parsedSegment = parseSimultaneousMelody(segmentContent, startingOctave);
    
    // Calculate the duration of this segment (longest track in beats)
    let maxDurationBeats = 0;
    const tracks = parsedSegment.tracks || [parsedSegment.notes];
    tracks.forEach(track => {
      if (track && track.length > 0) {
        const trackDuration = track.reduce((sum, note) => sum + (note.duration || 2), 0);
        maxDurationBeats = Math.max(maxDurationBeats, trackDuration);
      }
    });
    
    sequences.push({
      ...parsedSegment,
      loopCount: currentLoopCount,
      currentLoop: 0,
      durationBeats: maxDurationBeats,
      originalContent: segmentContent,
    });
    
    // Reset loop count for next segment (default is 1)
    currentLoopCount = 1;
  }
  
  // If we only got one sequence, just return it as-is (not sequential)
  if (sequences.length <= 1) {
    if (sequences.length === 1) {
      return sequences[0];
    }
    // Fallback
    return parseSimultaneousMelody(melodyString, startingOctave);
  }
  
  // Return sequential structure
  return {
    type: 'sequential',
    sequences: sequences,
    currentSequence: 0,
    totalSequences: sequences.length,
  };
}

/**
 * Mutates a melody track by randomly changing one note to a different note/sharp
 * @param {Array} originalTrack - The original parsed track
 * @param {string} originalContent - The original string content
 * @param {number} startingOctave - The starting octave
 * @returns {Array} - A new mutated track
 */
export function mutateMelodyTrack(originalTrack, originalContent, startingOctave = 4) {
  if (!originalTrack || originalTrack.length === 0) return originalTrack;
  
  // Check the mutation type to determine behavior
  const mutationType = originalTrack.mutationType || 'legacy';
  let mutatableIndices = [];
  
  if (mutationType === 'within-group') {
    // NEW: Asterisks within groups - mutate any note from the start (or previous asterisk) up to the current asterisk
    const hasMultipleZones = originalTrack.mutationTriggerPositions && originalTrack.mutationTriggerPositions.length > 0;
    
    if (hasMultipleZones) {
      let currentZone = originalTrack.currentMutationZone || 0;
      const triggerPositions = originalTrack.mutationTriggerPositions;
      
      // Loop back to the beginning if we've exhausted all zones
      if (currentZone >= triggerPositions.length) {
        currentZone = 0;
      }
      
      // For within-group asterisks: mutate any note from the zone start up to (but not including) the current asterisk position
      const asteriskPosition = triggerPositions[currentZone];
      
      // Determine the start of the current zone
      const zoneStart = currentZone === 0 ? 0 : triggerPositions[currentZone - 1];
      const zoneEnd = asteriskPosition; // Up to but not including the asterisk position
      
      // Find all notes in the range from zoneStart to zoneEnd
      // Prioritize unchanged notes, then previously mutated ones
      const unchangedIndices = [];
      const mutatedIndices = [];
      
      for (let i = zoneStart; i < Math.min(zoneEnd, originalTrack.length); i++) {
        const note = originalTrack[i];
        if (note.note !== '-') { // Allow 'rest', '_', and notes to mutate, but not standalone dashes
          if (note.isMutation) {
            mutatedIndices.push(i);
          } else {
            unchangedIndices.push(i);
          }
        }
      }
      
      // Prefer unchanged notes first, then fall back to mutated ones
      mutatableIndices = unchangedIndices.length > 0 ? unchangedIndices : mutatedIndices;
    } else {
      // If no zones defined, prioritize unchanged notes in the entire track
      const unchangedIndices = [];
      const mutatedIndices = [];
      
      originalTrack.forEach((note, index) => {
        if (note.note !== '-') { // Allow 'rest', '_', and notes to mutate
          if (note.isMutation) {
            mutatedIndices.push(index);
          } else {
            unchangedIndices.push(index);
          }
        }
      });
      
      // Prefer unchanged notes first, then fall back to mutated ones
      mutatableIndices = unchangedIndices.length > 0 ? unchangedIndices : mutatedIndices;
    }
  } else {
    // LEGACY: Original behavior for backwards compatibility
    const hasMultipleZones = originalTrack.mutationTriggerPositions && originalTrack.mutationTriggerPositions.length > 0;
    const hasSingleTrigger = originalTrack.mutationTriggerPosition !== undefined;
    
    if (hasMultipleZones) {
      // Legacy system: Support multiple mutation zones with looping
      let currentZone = originalTrack.currentMutationZone || 0;
      const triggerPositions = originalTrack.mutationTriggerPositions;
      
      // Loop back to the beginning if we've exhausted all zones
      if (currentZone >= triggerPositions.length) {
        currentZone = 0;
      }
      
      // Determine the range for the current mutation zone
      const zoneStart = currentZone === 0 ? 0 : triggerPositions[currentZone - 1];
      const zoneEnd = triggerPositions[currentZone];
      
      // Only mutate notes within the current zone
      for (let i = zoneStart; i < Math.min(zoneEnd, originalTrack.length); i++) {
        const note = originalTrack[i];
        if (note.note !== '-') { // Allow 'rest', '_', and notes to mutate, but not standalone dashes
          mutatableIndices.push(i);
        }
      }
    } else if (hasSingleTrigger && originalTrack.mutationTriggerPosition > 0) {
      // Legacy system: Only mutate notes/rests that appear before the trigger position
      for (let i = 0; i < Math.min(originalTrack.mutationTriggerPosition, originalTrack.length); i++) {
        const note = originalTrack[i];
        if (note.note !== '-') { // Allow 'rest', '_', and notes to mutate, but not standalone dashes
          mutatableIndices.push(i);
        }
      }
    } else {
      // Original behavior: find all notes and rests in the track (exclude only other types of rests like '-')
      originalTrack.forEach((note, index) => {
        if (note.note !== '-') { // Allow 'rest', '_', and notes to mutate
          mutatableIndices.push(index);
        }
      });
    }
  }
  
  if (mutatableIndices.length === 0) return originalTrack; // No notes or rests to mutate
  
  // Create a new track with mutations
  const mutatedTrack = [...originalTrack];
  
  // Mutate one random note from the available options
  if (mutatableIndices.length > 0) {
    const randomIndex = mutatableIndices[Math.floor(Math.random() * mutatableIndices.length)];
    const itemToMutate = originalTrack[randomIndex];
    const mutatedNote = createMutatedNote(itemToMutate, startingOctave, originalTrack);
    mutatedTrack[randomIndex] = mutatedNote;
  }
  
  // Preserve track-level metadata
  preserveTrackMetadata(mutatedTrack, originalTrack);
  
  return mutatedTrack;
}

// Helper function to create a mutated note
function createMutatedNote(itemToMutate, startingOctave, originalTrack) {
  // Define possible note mutations (natural notes + rest)
  const noteNames = ['C', 'D', 'E', 'F', 'G', 'A', 'B'];
  const mutationOptions = [...noteNames, '_']; // Include rest as a mutation option
  
  // Helper function to infer the appropriate waveType for mutation
  function inferWaveType(originalItem, track) {
    // If the item has a defined waveType, use it
    if (originalItem.waveType && originalItem.waveType !== null) {
      return originalItem.waveType;
    }
    
    // If not, try to find the most recent waveType from other notes in the track
    if (track && track.length > 0) {
      // Look backwards from the current item to find the last explicit waveType
      for (let i = track.length - 1; i >= 0; i--) {
        const trackItem = track[i];
        if (trackItem.waveType && trackItem.waveType !== null) {
          return trackItem.waveType;
        }
      }
    }
    
    // Final fallback to 'sine'
    return 'sine';
  }
  
  const inferredWaveType = inferWaveType(itemToMutate, originalTrack);
  
  // Handle rest-to-note mutation
  if (itemToMutate.note === 'rest' || itemToMutate.note === '_') {
    // Rest mutating to a note - pick a random note (never another rest)
    const randomNoteIndex = Math.floor(Math.random() * noteNames.length);
    const newNoteName = noteNames[randomNoteIndex].toLowerCase();
    
    // Try to preserve original octave if available
    let octaveToUse = itemToMutate.originalOctave || itemToMutate.octave || startingOctave || 4;
    
    // If no preserved octave, look for other notes in the track to get a reasonable octave
    if (!itemToMutate.originalOctave && !itemToMutate.octave && originalTrack.length > 1) {
      const otherNotes = originalTrack.filter(n => n.note !== 'rest' && n.note !== '_' && n.octave);
      if (otherNotes.length > 0) {
        // Use the most common octave from other notes
        const octaves = otherNotes.map(n => n.octave);
        const octaveCount = {};
        octaves.forEach(oct => octaveCount[oct] = (octaveCount[oct] || 0) + 1);
        octaveToUse = parseInt(Object.keys(octaveCount).reduce((a, b) => octaveCount[a] > octaveCount[b] ? a : b));
      }
    }
    
    // Create a new note mutation, preserving ALL modifier properties
    return {
      note: newNoteName,
      octave: octaveToUse,
      duration: itemToMutate.duration, // Keep the same duration
      waveType: inferredWaveType, // Use inferred waveType
      volume: itemToMutate.volume || 0.8, // Preserve or use default
      tone: noteToTone(newNoteName, octaveToUse),
      isMutation: true, // Mark this as a mutation for potential visual feedback
      // Preserve ALL modifier properties from original note
      struck: itemToMutate.struck, // Preserve struck flag
      swing: itemToMutate.swing, // Preserve swing timing
      swingAmount: itemToMutate.swingAmount, // Preserve swing amount
      toneShift: itemToMutate.toneShift, // Preserve Hz shift
      sonicDuration: itemToMutate.sonicDuration, // Preserve sonic extension
      isSpeech: itemToMutate.isSpeech, // Preserve speech flag (if any)
      text: itemToMutate.text, // Preserve speech text (if any)
      // Store original note info for potential restoration
      originalNote: itemToMutate.note,
      originalOctave: itemToMutate.octave
    };
  }
  
  // Handle note-to-something mutation (existing logic)
  // Get the current note in a normalized form for comparison
  const currentNote = itemToMutate.note.toLowerCase();
  
  // Create all possible mutations (notes + rest) but exclude the current note
  const allPossibleMutations = [];
  
  // Add all natural notes and valid sharps (excluding E# and B# which don't exist)
  noteNames.forEach(noteName => {
    const natural = noteName.toLowerCase();
    const sharp = noteName.toLowerCase() + 's';
    
    // Only add if different from current note
    if (natural !== currentNote) {
      allPossibleMutations.push(natural);
    }
    
    // Only add sharps for notes that have valid sharps (exclude E# and B# which don't exist)
    if (sharp !== currentNote && noteName !== 'E' && noteName !== 'B') {
      allPossibleMutations.push(sharp);
    }
  });
  
  // Add rest option if current note is not a rest
  if (currentNote !== 'rest' && currentNote !== '_') {
    allPossibleMutations.push('_');
  }
  
  if (allPossibleMutations.length === 0) {
    // Fallback: if somehow no options available, return original note
    // This should never happen in practice
    return itemToMutate;
  }
  
  // Pick a random mutation from available options
  const randomMutationIndex = Math.floor(Math.random() * allPossibleMutations.length);
  const newMutation = allPossibleMutations[randomMutationIndex];
  
  // Handle note-to-rest mutation
  if (newMutation === '_') {
    return {
      note: 'rest', // Use 'rest' to match parser format
      octave: itemToMutate.octave, // Preserve octave for potential back-mutation
      duration: itemToMutate.duration, // Keep the same duration
      waveType: inferredWaveType, // Use inferred waveType
      volume: itemToMutate.volume || 0.8, // Preserve volume or use default
      tone: null, // Rests don't have tones
      isMutation: true, // Mark this as a mutation for potential visual feedback
      // Preserve ALL modifier properties from original note
      struck: itemToMutate.struck, // Preserve struck flag
      swing: itemToMutate.swing, // Preserve swing timing
      swingAmount: itemToMutate.swingAmount, // Preserve swing amount
      toneShift: itemToMutate.toneShift, // Preserve Hz shift
      sonicDuration: itemToMutate.sonicDuration, // Preserve sonic extension
      isSpeech: itemToMutate.isSpeech, // Preserve speech flag (if any)
      text: itemToMutate.text, // Preserve speech text (if any)
      // Store original note info for potential restoration
      originalNote: itemToMutate.note,
      originalOctave: itemToMutate.octave
    };
  }
  
  // Handle note-to-note mutation
  const newNoteName = newMutation;
  
  return {
    note: newNoteName,
    octave: itemToMutate.octave || startingOctave,
    duration: itemToMutate.duration, // Keep the same duration
    waveType: inferredWaveType, // Use inferred waveType
    volume: itemToMutate.volume || 0.8, // Preserve or use default
    tone: noteToTone(newNoteName, itemToMutate.octave),
    isMutation: true, // Mark this as a mutation for potential visual feedback
    // Preserve ALL modifier properties from original note
    struck: itemToMutate.struck, // Preserve struck flag
    swing: itemToMutate.swing, // Preserve swing timing
    swingAmount: itemToMutate.swingAmount, // Preserve swing amount
    toneShift: itemToMutate.toneShift, // Preserve Hz shift
    sonicDuration: itemToMutate.sonicDuration, // Preserve sonic extension
    isSpeech: itemToMutate.isSpeech, // Preserve speech flag (if any)
    text: itemToMutate.text, // Preserve speech text (if any)
    // Store original note info for potential restoration
    originalNote: itemToMutate.note,
    originalOctave: itemToMutate.octave
  };
}

// Helper function to preserve track metadata
function preserveTrackMetadata(mutatedTrack, originalTrack) {
  if (originalTrack.mutationTriggerPosition !== undefined) {
    mutatedTrack.mutationTriggerPosition = originalTrack.mutationTriggerPosition;
  }
  if (originalTrack.mutationTriggerPositions !== undefined) {
    mutatedTrack.mutationTriggerPositions = originalTrack.mutationTriggerPositions;
  }
  if (originalTrack.currentMutationZone !== undefined) {
    mutatedTrack.currentMutationZone = originalTrack.currentMutationZone;
  }
  if (originalTrack.hasMutation !== undefined) {
    mutatedTrack.hasMutation = originalTrack.hasMutation;
  }
  if (originalTrack.originalContent !== undefined) {
    mutatedTrack.originalContent = originalTrack.originalContent;
  }
  if (originalTrack.mutationCount !== undefined) {
    mutatedTrack.mutationCount = originalTrack.mutationCount;
  }
  if (originalTrack.mutationType !== undefined) {
    mutatedTrack.mutationType = originalTrack.mutationType;
  }
}

/**
 * Extract all unique stample codes from a melody state (for preloading).
 * 
 * @param {Object} melodyState - The parsed melody state object
 * @returns {Set<string>} Set of unique painting codes (e.g., "abc123")
 */
export function extractStampleCodes(melodyState) {
  const codes = new Set();
  
  if (!melodyState) return codes;
  
  // Helper to extract codes from a notes array
  const extractFromNotes = (notes) => {
    if (!notes || !Array.isArray(notes)) return;
    for (const note of notes) {
      if (note.stampleCode) {
        codes.add(note.stampleCode);
      }
    }
  };
  
  // Single track
  if (melodyState.type === 'single' && melodyState.notes) {
    extractFromNotes(melodyState.notes);
  }
  // Parallel tracks
  else if ((melodyState.type === 'parallel' || melodyState.type === 'multi') && melodyState.tracks) {
    for (const track of melodyState.tracks) {
      extractFromNotes(track);
    }
  }
  // Sequential melody
  else if (melodyState.type === 'sequential' && melodyState.sequences) {
    for (const seq of melodyState.sequences) {
      if (seq.tracks) {
        for (const track of seq.tracks) {
          extractFromNotes(track);
        }
      }
      if (seq.notes) {
        extractFromNotes(seq.notes);
      }
    }
  }
  
  return codes;
}

/**
 * Extract all unique say texts from a melody state (for preloading TTS).
 * 
 * @param {Object} melodyState - The parsed melody state object
 * @returns {Set<string>} Set of unique say text strings
 */
export function extractSayTexts(melodyState) {
  const texts = new Set();
  
  if (!melodyState) return texts;
  
  // Helper to extract sayText from a notes array
  const extractFromNotes = (notes) => {
    if (!notes || !Array.isArray(notes)) return;
    for (const note of notes) {
      if (note.sayText) {
        texts.add(note.sayText);
      }
    }
  };
  
  // Single track
  if (melodyState.type === 'single' && melodyState.notes) {
    extractFromNotes(melodyState.notes);
  }
  // Parallel tracks
  else if ((melodyState.type === 'parallel' || melodyState.type === 'multi') && melodyState.tracks) {
    for (const track of melodyState.tracks) {
      extractFromNotes(track);
    }
  }
  // Sequential melody
  else if (melodyState.type === 'sequential' && melodyState.sequences) {
    for (const seq of melodyState.sequences) {
      if (seq.tracks) {
        for (const track of seq.tracks) {
          extractFromNotes(track);
        }
      }
      if (seq.notes) {
        extractFromNotes(seq.notes);
      }
    }
  }

  return texts;
}

// ── Playable state builders (shared by KidLisp's multi-track scheduler) ──────
// Turn a parsed melody (from parseSequentialMelody/parseSimultaneousMelody) into
// a runtime state with the scheduling fields the player and the highlighter both
// expect. Keeps note arrays by reference (no copy).

// Build a playable state for one sequence/segment (single or parallel).
export function buildSequenceState(seqParsed) {
  if (!seqParsed) return null;
  if (seqParsed.type === "parallel") {
    return {
      type: "parallel",
      tracks: seqParsed.tracks,
      trackStates: seqParsed.tracks.map((track, i) => ({
        trackIndex: i,
        track,
        noteIndex: 0,
        nextNoteTargetTime: 0,
        measurePosition: 0,
      })),
    };
  }
  const notes = seqParsed.tracks ? seqParsed.tracks[0] : seqParsed.notes || [];
  return { type: "single", notes, index: 0, nextNoteTargetTime: 0, measurePosition: 0 };
}

// Total beats a sequence/segment occupies (its longest track).
export function sequenceDurationBeats(seqParsed) {
  if (!seqParsed) return 0;
  const tracks =
    seqParsed.type === "parallel"
      ? seqParsed.tracks
      : [seqParsed.tracks ? seqParsed.tracks[0] : seqParsed.notes || []];
  let maxBeats = 0;
  for (const tr of tracks) {
    let b = 0;
    for (const n of tr || []) b += n.duration || 1;
    if (b > maxBeats) maxBeats = b;
  }
  return maxBeats;
}

// Build the top-level melody state for single / parallel / sequential.
export function buildMelodyState(parsed, { baseTempo = 500 } = {}) {
  if (!parsed) return null;

  if (parsed.type === "sequential") {
    return {
      type: "sequential",
      sequences: parsed.sequences,
      currentSequence: 0,
      currentSequenceState: buildSequenceState(parsed.sequences[0]),
      baseTempo,
      isFallback: false,
    };
  }

  if (parsed.type === "parallel") {
    return {
      type: "parallel",
      tracks: parsed.tracks,
      trackStates: parsed.tracks.map((track, i) => ({
        trackIndex: i,
        track,
        noteIndex: 0,
        nextNoteTargetTime: 0,
        measurePosition: 0,
      })),
      baseTempo,
      isFallback: false,
    };
  }

  // single (parseSimultaneousMelody returns { tracks:[track], type:'single' })
  const notes = parsed.tracks ? parsed.tracks[0] : parsed.notes || [];
  return {
    type: "single",
    notes,
    index: 0,
    nextNoteTargetTime: 0,
    measurePosition: 0,
    baseTempo,
    isFallback: !!parsed.isFallback,
  };
}

// ─── Auditory stream segregation ──────────────────────────────────────
//
// Wessel's acceptance test, made into a check. Alternate two timbres on a
// repeating pitch line and something audible and BINARY happens: with a
// small timbral distance you hear one line, and past a threshold the line
// splits into two interleaved streams, each with its own timbral identity
// ("Timbre Space as a Musical Control Structure", CMJ 3(2), 1979, p. 49;
// the effect is Bregman & Campbell's melodic fission / van Noorden's
// temporal coherence boundary).
//
// A melody string can already alternate `waveType` per note, so AC can write
// the split without meaning to — or on purpose. This reports which runs will
// split, and how confidently, rather than calling either outcome an error.

/**
 * Inter-onset interval that separates "obviously one line" from "obviously
 * two". Below `SPLIT_FAST_MS` a wide timbral jump segregates readily; past
 * `SPLIT_SLOW_MS` the notes are far enough apart in time to cohere no matter
 * how different they sound. Between them the rate factor ramps.
 */
const SPLIT_FAST_MS = 150;
const SPLIT_SLOW_MS = 800;

/**
 * Brightness separation, in Bark, at which an alternation reliably splits.
 * Bark is the right unit because segregation tracks critical-band distance,
 * which is exactly what Wessel's vertical axis was validated against.
 */
const SPLIT_BARK = 3.0;

/** Minimum alternating notes before a run is worth reporting. */
const SPLIT_MIN_RUN = 4;

/**
 * Find runs of notes whose wave type strictly alternates between two values.
 * Rests end a run: a gap is exactly the thing that lets a line re-cohere.
 */
function alternatingRuns(notes) {
  const runs = [];
  let start = null;
  const sounding = (n) => n && n.note && n.note !== "rest" && n.note !== "_";

  for (let i = 0; i < notes.length; i += 1) {
    const alternates =
      sounding(notes[i]) &&
      sounding(notes[i - 1]) &&
      sounding(notes[i - 2]) &&
      notes[i].waveType === notes[i - 2].waveType &&
      notes[i].waveType !== notes[i - 1].waveType;

    if (alternates) {
      if (start === null) start = i - 2;
    } else if (start !== null) {
      if (i - start >= SPLIT_MIN_RUN) runs.push({ start, end: i - 1 });
      start = null;
    }
  }
  if (start !== null && notes.length - start >= SPLIT_MIN_RUN) {
    runs.push({ start, end: notes.length - 1 });
  }
  return runs;
}

/**
 * Predict auditory stream segregation in a parsed melody track.
 *
 * @param {Array} notes - a parsed track (from `parseMelody` / a track of
 *   `parseSimultaneousMelody`), or a `{ notes }` / `{ tracks }` wrapper.
 * @param {object} [options]
 * @param {number} [options.baseTempo=500] - ms per beat, matching
 *   `buildMelodyState`. Rate is half the story; a slow alternation of very
 *   different timbres stays one line.
 * @param {number} [options.threshold=0.5] - report runs at or above this
 *   risk. Pass 0 to get every alternating run with its score.
 * @returns {Array} warnings, each `{ start, end, waves, brightnessGap,
 *   distance, iciMs, risk, splits, reason }`. `splits` is the binary call.
 */
export function streamSplitRisk(notes, options = {}) {
  const { baseTempo = 500, threshold = 0.5 } = options;
  const track = Array.isArray(notes)
    ? notes
    : notes?.notes || notes?.tracks?.[0] || [];
  if (track.length < SPLIT_MIN_RUN) return [];

  const warnings = [];
  for (const { start, end } of alternatingRuns(track)) {
    const a = track[start].waveType;
    const b = track[start + 1].waveType;
    const ta = WAVE_TIMBRE[a];
    const tb = WAVE_TIMBRE[b];
    // A run through `gm` / `stample` / `drum` has no measured timbre on at
    // least one side, so there is nothing honest to say about its distance.
    if (!ta || !tb) continue;

    const brightnessGap = Math.abs(ta.brightness - tb.brightness);
    const distance = waveDistance(a, b);

    // Mean inter-onset interval across the run.
    let beats = 0;
    for (let i = start; i <= end; i += 1) beats += track[i].duration || 1;
    const iciMs = (beats / (end - start + 1)) * baseTempo;

    const rate =
      iciMs <= SPLIT_FAST_MS
        ? 1
        : iciMs >= SPLIT_SLOW_MS
          ? 0
          : (SPLIT_SLOW_MS - iciMs) / (SPLIT_SLOW_MS - SPLIT_FAST_MS);

    // Wessel enlarged the difference "along the spectral energy distribution
    // axis" to make the line split, so brightness carries the prediction and
    // the full 2-D distance is reported alongside for context.
    const risk = Math.min(1, brightnessGap / SPLIT_BARK) * rate;
    if (risk < threshold) continue;

    warnings.push({
      start,
      end,
      waves: [a, b],
      brightnessGap,
      distance,
      iciMs,
      risk,
      splits: risk >= 0.5,
      reason:
        `notes ${start}-${end} alternate ${a}/${b} ` +
        `(${brightnessGap.toFixed(2)} Bark apart) every ${Math.round(iciMs)}ms — ` +
        (risk >= 0.5
          ? "expect two interleaved streams, not one line"
          : "borderline; may read as one line"),
    });
  }
  return warnings;
}

// ─── Perceptual onset (p-centers) ─────────────────────────────────────
//
// Wessel's other rhythmic consequence, and the one he asks synthesis software
// to fix: "when we alter the properties of the attack of the tone, we are also
// likely to influence the temporal location of the perceived onset... both the
// fine tuning of rhythm in music and psychoacoustic research will benefit
// greatly if the control software of our synthesis systems allows easy and
// flexible adjustment of physical onset times" (CMJ 3(2), 1979, p. 50, citing
// Morton, Marcus & Frankish on perceptual centres in speech).
//
// A melody string can change wave type note to note, and AC's waves differ in
// rise time by two orders of magnitude — `square` is instantaneous, `whistle`
// takes ~46 ms to reach full level. Play them alternately on a metronomic grid
// and the grid stops sounding metronomic, even though every physical onset is
// exactly where it was asked to be. The notes are on time; the beats are not.

/**
 * Where a note's perceived onset sits after its physical one, as a fraction
 * of the wave's 10→90% rise time. Gordon (1987) found perceptual attack time
 * tracks rise time closely for musical tones; the exact coefficient is
 * instrument-dependent, so this is a calibration constant and not a measured
 * quantity. Raising it makes slow-attack waves pull further forward.
 */
const P_CENTER_FRACTION = 0.6;

/** Corrections smaller than this are dropped — see `pCenterShiftsMs`. */
const P_CENTER_EPSILON_MS = 0.005;

/** How far a wave's perceived onset lags its physical onset, in ms. */
export function perceivedOnsetLagMs(waveType) {
  const t = WAVE_TIMBRE[waveType];
  return t ? t.riseMs * P_CENTER_FRACTION : 0;
}

/**
 * Per-note onset corrections, in milliseconds, for a parsed track.
 *
 * Each note is pulled EARLIER by its own perceptual lag, so its p-center —
 * not its physical start — lands on the beat. The corrections are then
 * re-centred to mean zero, because only the differences between notes are
 * audible: shifting a whole track by a constant just moves the track.
 *
 * Returns an array of shifts (negative = play earlier) parallel to `notes`.
 */
export function pCenterShiftsMs(notes) {
  const track = Array.isArray(notes) ? notes : notes?.notes || notes?.tracks?.[0] || [];
  if (!track.length) return [];

  const lags = track.map((n) => perceivedOnsetLagMs(n?.waveType));
  // Rests are not heard, so they must not drag the average around.
  const sounding = track
    .map((n, i) => (n && n.note && n.note !== "rest" && n.note !== "_" ? lags[i] : null))
    .filter((v) => v !== null);
  if (!sounding.length) return track.map(() => 0);

  const mean = sounding.reduce((a, b) => a + b, 0) / sounding.length;
  // Snap sub-sample corrections to zero. A uniform-timbre track subtracts a
  // mean equal to every term and should come out untouched — floating point
  // leaves ~1e-15 ms behind instead, which is inaudible but means the
  // "existing music is not disturbed" guarantee would be approximate rather
  // than exact. P_CENTER_EPSILON_MS is well under one sample at any rate AC
  // runs at.
  return lags.map((lag) => {
    const shift = -(lag - mean);
    return Math.abs(shift) < P_CENTER_EPSILON_MS ? 0 : shift;
  });
}

/**
 * Apply `pCenterShiftsMs` to a cumulative start-time timeline.
 *
 * The total loop length is deliberately untouched — this fixes where notes sit
 * INSIDE the bar, never how long the bar is, so a corrected loop still lines
 * up with everything else. Starts are kept non-decreasing and non-negative so
 * a scheduler that scans for "the last start at or before now" cannot be
 * walked backwards by a correction.
 *
 * @param {number[]} starts - cumulative note start offsets in ms
 * @param {Array} notes - the parsed track those offsets came from
 * @returns {number[]} corrected starts, same length
 */
export function applyPCenterShifts(starts, notes) {
  const shifts = pCenterShiftsMs(notes);
  if (shifts.length !== starts.length) return starts.slice();
  const out = new Array(starts.length);
  let floorMs = 0;
  for (let i = 0; i < starts.length; i += 1) {
    out[i] = Math.max(floorMs, starts[i] + (shifts[i] || 0));
    floorMs = out[i];
  }
  return out;
}

export function parseClockMelody(source, octave = 4) {
  const score = parseSequentialMelody(convertNotepatNotation(source, octave), octave);
  for (const section of score.sequences || [score]) {
    for (const track of section.tracks) {
      for (const n of track) {
        if (n.note === "rest" || n.isSpeech) continue;
        if (!["sine", "triangle", "square", "sawtooth", "noise-white", "harp", "whistle"].includes(n.waveType) && !gmVoiceNumber(n.waveType)) continue;
        n.synth = { type: n.waveType, tone: noteToTone(n.note, n.octave),
          beats: n.sonicDuration ?? n.duration, volume: n.volume };
      }
    }
  }
  return score;
}
