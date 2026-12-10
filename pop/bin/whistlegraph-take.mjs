// One ElevenLabs take of a whistlegraph voice's lyric, with each syllable's span from the letter timings.
import { readFileSync, writeFileSync } from "node:fs";
import { elevenLabsKey } from "/Users/jas/aesthetic-computer/pop/bin/elevenlabs-key.mjs";
const [out, text, ...find] = process.argv.slice(2);
const lib = JSON.parse(readFileSync("/Users/jas/aesthetic-computer/aesthetic-computer-vault/voice/jeffrey-phonemes/library.json", "utf8"));
const res = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${lib.voice_id}/with-timestamps?output_format=mp3_44100_128`, {
  method: "POST", headers: { "xi-api-key": elevenLabsKey(), "content-type": "application/json" },
  body: JSON.stringify({ text, model_id: "eleven_v4", voice_settings: lib.voice_settings }),
});
if (!res.ok) { console.error(res.status, await res.text()); process.exit(1); }
const j = await res.json(), al = j.alignment, said = al.characters.join("").toLowerCase();
const syllables = []; let pos = Math.max(0, said.indexOf("]") + 1);
for (const word of find) {
  const at = said.indexOf(word, pos);
  if (at < 0) throw new Error(`"${word}" not found in "${said}"`);
  const end = at + word.length - 1;
  syllables.push({ text: word, from: al.character_start_times_seconds[at], to: al.character_end_times_seconds[end] });
  pos = end + 1;
}
writeFileSync(`${out}.mp3`, Buffer.from(j.audio_base64, "base64"));
writeFileSync(`${out}.json`, JSON.stringify({ text, voice: "jeffrey-pvc", model: "eleven_v4", syllables, alignment: al }, null, 1));
console.log(syllables.map((s) => `${s.text} ${s.from.toFixed(2)}–${s.to.toFixed(2)}`).join(" · "));
