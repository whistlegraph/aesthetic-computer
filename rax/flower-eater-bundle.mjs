// Pack the tested AC modules for both the jukebox and the offline player.
import { readFile } from "node:fs/promises";
import { FORMAT, VERSION, validateGame } from "../system/public/oskie/format.mjs";

const root = new URL("../system/public/aesthetic.computer/lib/flower-eater/", import.meta.url);
const sources = [
  "cartridge",
  "game",
  "meadow",
  "voice",
  "scene",
  "lettering",
  "pen",
  "flowers",
  "girl",
  "print",
];

export async function flowerEaterBundle() {
  const files = Object.fromEntries(
    await Promise.all(
      sources.map(async (name) => {
        const path = name + ".mjs";
        return [
          path,
          { type: "text/javascript", text: await readFile(new URL(path, root), "utf8") },
        ];
      }),
    ),
  );
  const mp3 = await readFile(new URL("radio.mp3", root));
  files["radio.mp3"] = { type: "audio/mpeg", base64: mp3.toString("base64") };
  return validateGame({
    format: FORMAT,
    version: VERSION,
    manifest: {
      slug: "flower-eater",
      title: "Flower Eater",
      author: "@jeffrey / aesthetic.computer",
      entry: "cartridge.mjs",
      runtime: "ac-game-1",
      mode: "own",
      description:
        "A one-minute whistlegraph. Tap, press Space or squeeze RT as she reaches a flower.",
    },
    files,
  });
}
