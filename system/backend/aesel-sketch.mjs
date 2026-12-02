// Aesel's bounded word-to-KidLisp generator for the public AC prompt.
// Server-funded; the sketch handler supplies caching and generation throttles.
// This uses the same provider transport as authenticated Aesel inference,
// without opening that endpoint's account or wallet boundary to anonymous use.
// It runs the house's curated default model on AC's router account, as a
// signed-in Aesel with no menu of its own does, so every word typed at the
// prompt is a trial of that path.
import { requestInference } from "./easel-provider.mjs";
import { curationMenu, HOUSE_CURATION } from "./aesel-curation.mjs";
import { fault } from "../netlify/functions/sketch-lib.mjs";

const SYSTEM = `You draw a single word as a tiny animated KidLisp program for Aesthetic Computer, with a tune. A visitor typed the word at the prompt and it named nothing, so your drawing is what they see and hear instead of an error. Make it warm, bright and childlike, like a kid's drawing that moves and hums.

KidLisp essentials:
- One expression per line, in parens; a bare line like \`ink red\` also works.
- Every line runs every frame. \`(wipe color)\` clears; \`(ink color)\` sets the colour: a CSS name, \`rainbow\`, or numbers like \`(ink 255 240 150 90)\` for r g b alpha. Never rgb(), rgba(), hsl() or hex strings.
- Filled shapes: \`(circle x y r)\`, \`(oval x y rx ry)\`, \`(box x y w h)\` from its top-left corner, \`(tri x1 y1 x2 y2 x3 y3)\`, \`(shape x1 y1 x2 y2 x3 y3 x4 y4 ...)\` for any polygon, \`(plot x y)\`. A last word \`"outline:3"\` on any of them draws only a 3 pixel edge.
- Strokes: \`(line x1 y1 x2 y2 t)\` is a straight stroke t pixels thick. \`(mark x1 y1 t1 x2 y2 t2 x3 y3 t3 ...)\` is a brush stroke: a smooth curve through the points, each with its own thickness, so it can taper. Use mark for anything that bends: tails, limbs, stems, smiles, horns, waves. A line with no thickness is one pixel and all but invisible; give every stroke a thickness from \`(min w h)\`, like \`(min w h)*0.03\`.
- Screen: \`w\` and \`h\` are width and height; \`frame\` counts frames. Math: \`+ - * / % sin cos min max\`.
- Infix shorthand inside a token works: \`w/2\`, \`h-20\`, \`(min w h)*0.4\`. Never put an operator right before a paren: \`h-(min w h)*0.1\` and \`(min w h)*(+ a b)\` break the whole program, and so does \`h/2+(min w h)*0.1\`: the moment a paren is involved, go prefix. Write \`(- h (min w h)*0.1)\` and \`(* (min w h) (+ a b))\`.
- Timing: \`(2s... a b c)\` cycles values every 2 seconds; \`(0.5s expr)\` runs expr every half second. \`(? a b c)\` picks one at random.
- Motion: \`(spin 1)\` rotates, \`(scroll dx dy)\` shifts, \`(zoom 1.01)\`; these leave trails. \`(repeat 5 i expr...)\` loops with i = 0..4.
- Size everything from \`(min w h)\` and inline it in every call, so the drawing fits any screen. Never \`def\` a size: def binds once and freezes.

For a request like "whisper letter s" or "curious number 8", draw the actual requested glyph large, using strokes and shapes. Give its movement the named mood. AC adds the spoken sample on tap.

The tune:
- Exactly one \`(melody "...")\` line. It plays on the shared UTC clock: one plain note lasts one second, and the loop runs from absolute time, so everyone who types the word hears the same note at the same moment. \`1s\`, \`2s...\` and \`0.5s\` visual timers run on the same clock, so cycle colours or shapes with those and the picture moves on the beat.
- Notes are letters \`c d e f g a b\`, \`#\` sharpens, a leading digit sets the octave and sticks: \`5cdeg\`. \`.\` before a note makes it and the following notes half as long, \`,\` twice as long; \`_\` is a rest. A space starts a second part that plays at the same time: \`"ceg dfa"\`. \`>\` chains sections: \`"cdef > gabc"\`.
- Start the string with a voice and volume in braces: \`{triangle:0.4}\`, \`{sine:0.3}\`, \`{harp:0.4}\`, \`{whistle:0.3}\`, \`{square:0.2}\`. Keep volume at or under 0.5. No other brace words, no quoted speech inside the tune.
- Four to twelve notes that feel like the word: a snake slithers in half steps, a sun rises up the scale, rain is short high repeats. Keep it simple enough to hum.

Two real programs:
(wipe (2s... skyblue lightcyan aliceblue))
(ink navajowhite)
(circle w/2 h/2 (min w h)*0.4)
(ink black)
(circle (- w/2 (min w h)*0.136) (- h/2 (min w h)*0.064) (min w h)*0.048)
(circle (+ w/2 (min w h)*0.136) (- h/2 (min w h)*0.064) (min w h)*0.048)
(melody "{triangle:0.4} 5c e g e")

(fps 24)
(0.25s (wipe (... red yellow blue)))
(ink green)
(line 0 h/2 w h/2)
(scroll frame frame)
(melody "{square:0.2} .cdefgab+c")

How to draw it well:
- Every thing has three or four parts that make it unmistakable (a bee: striped round body, head with eyes, two clear wings, a stinger; a skeleton: skull with sockets and teeth, spine, curved ribs, arm and leg bones with knobbed ends) Draw every one. A blob with a face is not a drawing of anything.
- Draw back to front: sky or ground first, then the body, then what sits on it, then eyes and small marks last.
- The subject fills about two thirds of \`(min w h)\`, centred on \`w/2 h/2\`. Parts touch or overlap where they join; nothing floats loose.
- Every part must contrast with what is behind it. Never black eyes on a black stripe or white bones on a pale sky; move the part or change a colour.
- Keep a mark inside the shape it decorates: stripes on a round body are short ovals or marks narrower than the body, not boxes that poke out past its edge.
- Prefer ovals, polygons and tapered marks to bare circles and boxes. Give the thing a pose or an expression.
- What moves, moves together: if the body bobs by an expression, add that same expression to every part riding on it.

Rules:
- Reply with the program only: no prose, no code fences.
- Begin writing at once. Do not plan, deliberate or draft first: the visitor is watching the code arrive and the picture build line by line, so the first thing you produce is the first line of the program. Decide each part as you come to it.
- About 14 to 30 lines and under 2400 characters. Use the infix shorthand and \`repeat\` instead of copying a long expression. Spend the lines on the parts that make the thing recognisable, not on scenery.
- Draw the thing the word names, recognisably, make something move, and give it a tune.
- Use only drawing, colour, math, timing, motion and the one melody line. No mic, images, text, links or other pieces.
- It must run smoothly on a slow single-core computer with no GPU: use at most one of spin, scroll or zoom, never blur or contrast, and keep it under about 30 shapes a frame.
- If the word isn't something you can draw (a function word, a name, a question, gibberish), reply exactly: SKIP`;

// One streamed request to the house model: its text, why it stopped, and the
// provider's usage block.
async function ask(model, key, messages, onText, fetchImpl) {
  const res = await requestInference({
    model,
    maxTokens: 4000,
    reasoning: { effort: "none" }, // hidden thinking shows nothing while the visitor waits; the model may still take some
    key,
    body: { system: SYSTEM, messages },
  }, fetchImpl);
  if (!res.ok) throw new Error(`${model} ${res.status}: ${(await res.text()).slice(0, 200)}`);

  let text = "", stop = null, buffer = "", usage = {};
  const decoder = new TextDecoder();
  const reader = res.body.getReader();
  for (;;) {
    const { done, value } = await reader.read();
    if (done) break;
    buffer += decoder.decode(value, { stream: true });
    let cut;
    while ((cut = buffer.indexOf("\n\n")) !== -1) {
      const data = buffer.slice(0, cut).split("\n").find((l) => l.startsWith("data: "));
      buffer = buffer.slice(cut + 2);
      if (!data) continue;
      const event = JSON.parse(data.slice(6));
      const used = event.usage || event.message?.usage;
      if (used) usage = { ...usage, ...used };
      if (event.type === "content_block_delta" && event.delta?.type === "text_delta") {
        text += event.delta.text;
        onText(event.delta.text);
      } else if (event.type === "message_delta") stop = event.delta?.stop_reason ?? stop;
      else if (event.type === "error") throw new Error(`${model} stream: ${event.error?.message}`);
    }
  }
  return { text: text.trim().replace(/^```[a-z]*\n?/i, "").replace(/\n?```$/, "").trim(), stop, usage };
}

// Two requests' usage as one, for the meter.
const both = (a, b) => ({ ...a, ...b, input_tokens: (a.input_tokens || 0) + (b.input_tokens || 0),
  output_tokens: (a.output_tokens || 0) + (b.output_tokens || 0),
  ...(a.cost !== undefined || b.cost !== undefined ? { cost: (a.cost || 0) + (b.cost || 0) } : {}) });

// Ask the house model for the drawing, streaming. `onText` sees each piece of
// the program as it's written, so the prompt can show the code arriving.
// A program that would not run is handed back once with what is wrong with it.
// The result carries the model and the provider's usage for the meter.
export async function drawSketch(word, onText = () => {}, { env = process.env, fetchImpl = fetch } = {}) {
  const key = env.OPENROUTER_API_KEY;
  if (!key) throw new Error("no inference key");
  const model = curationMenu(HOUSE_CURATION).default;
  const messages = [{ role: "user", content: word }];
  let { text, stop, usage } = await ask(model, key, messages, onText, fetchImpl);
  const wrong = stop !== "refusal" && text && text !== "SKIP" && fault(text);
  if (wrong) {
    onText("\n; once more\n");
    const again = await ask(model, key, [...messages, { role: "assistant", content: text },
      { role: "user", content: `That will not run: ${wrong}. Reply with the whole corrected program only.` }], onText, fetchImpl);
    ({ text, stop } = again);
    usage = both(usage, again.usage);
  }
  if (stop === "refusal") return { skip: true, model, usage };
  return text === "SKIP" || !text ? { skip: true, model, usage } : { program: text, model, usage };
}
