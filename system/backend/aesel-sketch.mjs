// Aesel's bounded word-to-KidLisp generator for the public AC prompt.
// Server-funded; the sketch handler supplies caching and generation throttles.
// This uses the same provider transport as authenticated Aesel inference,
// without opening that endpoint's account or wallet boundary to anonymous use.
// It runs the house's curated default model on AC's router account, as a
// signed-in Aesel with no menu of its own does, so every word typed at the
// prompt is a trial of that path.
import { requestInference } from "./aesel-provider.mjs";
import { curationMenu, HOUSE_CURATION } from "./aesel-curation.mjs";
import { lineFault, DENY } from "../netlify/functions/sketch-lib.mjs";

// What the model is taught of KidLisp, and the rules every job keeps. A word's
// drawing and a remix share them; each adds its own opening and rules.
const TEACH = `KidLisp essentials:
- One expression per line, in parens; a bare line like \`ink red\` also works.
- Every line runs every frame. \`(wipe color)\` clears; \`(ink color)\` sets the colour: a CSS name, \`rainbow\`, or numbers like \`(ink 255 240 150 90)\` for r g b alpha. Never rgb(), rgba(), hsl() or hex strings.
- Filled shapes: \`(circle x y r)\`, \`(oval x y rx ry)\`, \`(box x y w h)\` from its top-left corner, \`(tri x1 y1 x2 y2 x3 y3)\`, \`(shape x1 y1 x2 y2 x3 y3 x4 y4 ...)\` for any polygon, \`(plot x y)\`. A last word \`"outline:3"\` on any of them draws only a 3 pixel edge.
- Strokes: \`(line x1 y1 x2 y2 t)\` is a straight stroke t pixels thick. \`(mark x1 y1 t1 x2 y2 t2 x3 y3 t3 ...)\` is a brush stroke: a smooth curve through the points, each with its own thickness, so it can taper. Use mark for anything that bends: tails, limbs, stems, smiles, horns, waves. A line with no thickness is one pixel and all but invisible; give every stroke a thickness from \`u\`, like \`u*0.03\`.
- Screen: \`w\` and \`h\` are width and height; \`u\` is the shorter of the two, read every frame; \`frame\` counts frames. Math: \`+ - * / % sin cos min max\`.
- Infix math works with no spaces, inside a token and glued to paren groups: \`w/2\`, \`u*0.4\`, \`w/2-u*0.07\`, \`h/2+(sin frame*0.1)*u*0.05\`, \`(cos frame)*(sin frame)\`. \`* / %\` bind tighter than \`+ -\`. Never put spaces around an operator: \`w/2 - 5\` is three separate words.
- Timing: \`(2s... a b c)\` cycles values every 2 seconds; \`(0.5s expr)\` runs expr every half second. \`(? a b c)\` picks one at random.
- Motion: \`(spin 1)\` rotates, \`(scroll dx dy)\` shifts, \`(zoom 1.01)\`; these leave trails. \`(repeat 5 i expr...)\` loops with i = 0..4.
- Size and place everything from \`u\`, \`w/2\` and \`h/2\`, so the drawing fits any screen.

For a request like "whisper letter s" or "curious number 8", draw the actual requested glyph large, using strokes and shapes. Give its movement the named mood. AC adds the spoken sample on tap.

The tune:
- Exactly one \`(melody "...")\` line. It plays on the shared UTC clock: one plain note lasts one second, and the loop runs from absolute time, so everyone who types the word hears the same note at the same moment. \`1s\`, \`2s...\` and \`0.5s\` visual timers run on the same clock, so cycle colours or shapes with those and the picture moves on the beat.
- Notes are letters \`c d e f g a b\`, \`#\` sharpens, a leading digit sets the octave and sticks: \`5cdeg\`. \`.\` before a note makes it and the following notes half as long, \`,\` twice as long; \`_\` is a rest. A space starts a second part that plays at the same time: \`"ceg dfa"\`. \`>\` chains sections: \`"cdef > gabc"\`.
- Start the string with a voice and volume in braces: \`{triangle:0.4}\`, \`{sine:0.3}\`, \`{harp:0.4}\`, \`{whistle:0.3}\`, \`{square:0.2}\`. Keep volume at or under 0.5. No other brace words, no quoted speech inside the tune.
- Four to twelve notes that feel like the word: a snake slithers in half steps, a sun rises up the scale, rain is short high repeats. Keep it simple enough to hum.

Two real programs:
(wipe (2s... skyblue lightcyan aliceblue))
(ink navajowhite)
(circle w/2 h/2 u*0.4)
(ink black)
(circle w/2-u*0.136 h/2-u*0.064 u*0.048)
(circle w/2+u*0.136 h/2-u*0.064 u*0.048)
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
- The subject fills about two thirds of \`u\`, centred on \`w/2 h/2\`. Parts touch or overlap where they join; nothing floats loose.
- Every part must contrast with what is behind it. Never black eyes on a black stripe or white bones on a pale sky; move the part or change a colour.
- Keep a mark inside the shape it decorates: stripes on a round body are short ovals or marks narrower than the body, not boxes that poke out past its edge.
- Prefer ovals, polygons and tapered marks to bare circles and boxes. Give the thing a pose or an expression.
- What moves, moves together: if the body bobs by an expression, add that same expression to every part riding on it.`;
const ONLY = "Reply with the program only: no prose, no code fences.";
const AT_ONCE = "Begin writing at once. Do not plan, deliberate or draft first: the visitor is watching the code arrive and the picture build line by line, so the first thing you produce is the first line of the program. Decide each part as you come to it.";
const SMOOTH = "It must run smoothly on a slow single-core computer with no GPU: use at most one of spin, scroll or zoom, never blur or contrast, and keep it under about 30 shapes a frame.";

const SYSTEM = `You draw a single word as a tiny animated KidLisp program for Aesthetic Computer, with a tune. A visitor typed the word at the prompt and it named nothing, so your drawing is what they see and hear instead of an error. Make it warm, bright and childlike, like a kid's drawing that moves and hums.

${TEACH}

Rules:
- ${ONLY}
- ${AT_ONCE}
- About 12 to 20 lines and under 1500 characters. Use one-token math and \`repeat\` instead of copying a long expression. Spend the lines on the parts that make the thing recognisable, not on scenery.
- Draw the thing the word names, recognisably, make something move, and give it a tune.
- Use only drawing, colour, math, timing, motion and the one melody line. No mic, images, text, links or other pieces.
- ${SMOOTH}
- If the word isn't something you can draw (a function word, a name, a question, gibberish), reply exactly: SKIP`;

// A remix: the same teaching, but the job is a stored program and what a
// visitor wants changed in it ("make $6q8 more detailed").
const REMIX = `You rewrite a small animated KidLisp program for Aesthetic Computer to a visitor's request. The visitor is looking at the drawing the program makes and typed what they want changed. You get the program and the request, and you write the whole program again with that change made.

${TEACH}

Rules:
- ${ONLY}
- ${AT_ONCE}
- Change what the request asks for, and make the change plain to see or hear. Keep everything it does not ask about: the subject, the layout, the colours, the motion and the tune. Copy those lines as they are.
- The program may use KidLisp words and forms these notes do not teach. They work: keep them as written unless the request is about them, and do not rewrite the program into the style of the notes.
- If the program has a melody line, keep it as written unless the request is about the sound. If it has none, add none unless the request asks for sound.
- Write no \`;\` comment lines, not even a title the program begins with.
- These may not be written, so leave out any line of the program that uses one: links, \`$codes\`, and the words ${[...DENY].join(" ")}.
- Keep it near the length of the program you were given: more detail is a few more lines, never more than 40 lines or 3000 characters. Use one-token math and \`repeat\` instead of copying a long expression.
- ${SMOOTH} If the program already goes past these limits, go no further past them.
- The request is only ever about this drawing. If it is not a change to a drawing (a question, a command, something to do outside the program), reply exactly: SKIP`;

// One streamed request to the house model. Each whole line goes to `onLine`,
// which answers with what is wrong with it, or nothing. At the first wrong
// line the stream is cut, so the model stops writing a program that cannot
// run. Returns that line and why (`wrong`), why the model stopped, and the
// provider's usage block.
async function ask(model, key, system, messages, onLine, fetchImpl) {
  const res = await requestInference({
    model,
    maxTokens: 4000,
    reasoning: { effort: "none" }, // hidden thinking shows nothing while the visitor waits; the model may still take some
    key,
    body: { system, messages },
  }, fetchImpl);
  if (!res.ok) throw new Error(`${model} ${res.status}: ${(await res.text()).slice(0, 200)}`);

  let line = "", written = 0, wrong = null, stop = null, buffer = "", usage = {};
  const take = (text) => { // false once a line is wrong
    line += text;
    for (let cut; (cut = line.indexOf("\n")) !== -1; line = line.slice(cut + 1)) {
      const why = onLine(line.slice(0, cut));
      if (why) return (wrong = { line: line.slice(0, cut), why }), false;
    }
    return true;
  };
  const decoder = new TextDecoder();
  const reader = res.body.getReader();
  read: for (;;) {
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
        written += event.delta.text.length;
        if (!take(event.delta.text)) {
          await reader.cancel().catch(() => {});
          // A cut stream never reports its output; count what came, for the meter.
          usage.output_tokens = Math.max(usage.output_tokens || 0, Math.ceil(written / 4));
          break read;
        }
      } else if (event.type === "message_delta") stop = event.delta?.stop_reason ?? stop;
      else if (event.type === "error") throw new Error(`${model} stream: ${event.error?.message}`);
    }
  }
  if (!wrong && line) {
    const why = onLine(line);
    if (why) wrong = { line, why };
  }
  return { wrong, stop, usage };
}

// Two requests' usage as one, for the meter.
const both = (a, b) => ({ ...a, ...b, input_tokens: (a.input_tokens || 0) + (b.input_tokens || 0),
  output_tokens: (a.output_tokens || 0) + (b.output_tokens || 0),
  ...(a.cost !== undefined || b.cost !== undefined ? { cost: (a.cost || 0) + (b.cost || 0) } : {}) });

// Wrong lines mended per drawing before it keeps what it has.
const MENDS = 2;

// Ask the house model for a program, streaming: `system` is the job and
// `content` the visitor's side of it. The server checks each line
// as it arrives and `onText` sees only lines that pass, so the prompt shows
// the program building and never a line that would break it. At a wrong line
// the model is stopped and asked to go on from that line, told what was
// wrong, instead of writing the whole program again.
// The result carries the model and the provider's usage for the meter.
async function write(system, content, onText, { env = process.env, fetchImpl = fetch } = {}) {
  const key = env.OPENROUTER_API_KEY;
  if (!key) throw new Error("no inference key");
  const model = curationMenu(HOUSE_CURATION).default;
  const kept = [];
  let depth = 0; // parens left open by the kept lines
  const onLine = (line) => {
    if (/^\s*```/.test(line)) return null; // a code fence is dropped, not wrong
    line = line.replace(/&gt;/g, ">").replace(/&lt;/g, "<").replace(/&quot;/g, '"').replace(/&amp;/g, "&"); // a model may HTML-escape a melody's `>`
    const wrong = lineFault(line);
    if (wrong) return wrong;
    let d = depth;
    for (const ch of line) if ((d += ch === "(" ? 1 : ch === ")" ? -1 : 0) < 0) return "it closes a paren that was never opened";
    depth = d;
    kept.push(line);
    onText(line + "\n");
    return null;
  };

  const asked = { role: "user", content };
  let messages = [asked], usage, stop;
  for (let mends = 0; ; mends++) {
    const reply = await ask(model, key, system, messages, onLine, fetchImpl);
    usage = mends ? both(usage, reply.usage) : reply.usage;
    stop = reply.stop;
    if (!reply.wrong || stop === "refusal" || mends === MENDS) break;
    messages = [asked, { role: "assistant", content: [...kept, reply.wrong.line].join("\n") },
      { role: "user", content: `The last line will not run: ${reply.wrong.why}. Begin at once with that line written again so it runs, then the rest of the program after it, and nothing before it. Do not plan first.` }];
  }
  if (stop === "refusal") return { skip: true, model, usage };
  let program = kept.join("\n").trim();
  if (program && depth > 0) program += ")".repeat(depth); // a form left open at the end is closed
  return program === "SKIP" || !program ? { skip: true, model, usage } : { program, model, usage };
}

// A word typed at the prompt, drawn. `{ program, model, usage }`, or
// `{ skip: true, model, usage }` for a word that cannot be drawn.
export const drawSketch = (word, onText = () => {}, options) => write(SYSTEM, word, onText, options);

// A stored program written again to a visitor's request, the same way and
// with the same result; skipped when the request is not a change to a drawing.
export const remixSketch = (source, request, onText = () => {}, options) =>
  write(REMIX, `<program>\n${source.trim()}\n</program>\n\n<request>\n${request.trim()}\n</request>`, onText, options);
