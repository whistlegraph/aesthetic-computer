#!/usr/bin/env node
// rax-voice.mjs — the sung lines slab's Rax awareness plays when someone enters Rax, walks, or leaves
// (slab/menubar-swift RaxAwareness.swift): jeffrey's voice (ElevenLabs take), chanted onto notes
// with a whistle on the same tune two octaves up (aesthetivox-chant.py).
//   rax-voice guest          the three lines for a guest, where they are not yet made
//   rax-voice cheese         the three lines for @cheese: one paid take a line, about 25 letters each
//   rax-voice guest --again  make them over
// The menu bar looks for <slab home>/sounds/rax/<enter|walk|exit>-<name>.wav and, where one is missing, runs
// ~/.local/bin/rax-voice (a link to the wrapper beside this file) so it is there the next time. Until then it uses the system voice.
import { execFileSync } from "node:child_process";
import { existsSync, mkdirSync, mkdtempSync, renameSync, rmSync } from "node:fs";
import { homedir, tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url)), repo = join(here, "../..");
const [who = "guest", flag] = process.argv.slice(2);
const slug = who.replace(/^@/, "").toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, "") || "guest";
const guest = slug === "guest";
// A handle is said as its words: two_words → "two words". One note carries the whole name.
const said = guest ? "a guest" : slug.replace(/-/g, " ");
// The tunes, in A. Enter climbs to the high E, walking circles A B C# B A B, exit comes down the scale to A.
// `name` is the subject's notes for each line: a pickup and a note for "a guest", one note for a handle.
const LINES = {
  enter: { tail: "entered racks", name: guest ? ["E3", "A3"] : ["A3"], sung: [["en", "C#4"], ["tered", "B3"], ["racks", "E4"]] },
  walk: { tail: "is walking around", name: guest ? ["E3", "A3"] : ["A3"], sung: [["is", "B3"], ["walk", "C#4"], ["ing", "B3"], ["a", "A3"], ["round", "B3"]] },
  exit: { tail: "left racks", name: guest ? ["E4", "C#4"] : ["C#4"], sung: [["left", "B3"], ["racks", "A3"]] },
};
// "racks" is how the take is asked for rax: given "rax" it has spelt the letters out (2026-12-19).
const subject = guest ? ["a", "guest"] : [said];
const out = join(process.env.SLAB_HOME || join(homedir(), ".local/share/slab"), "sounds/rax");
mkdirSync(out, { recursive: true });
const work = mkdtempSync(join(tmpdir(), "rax-voice-"));
try {
  for (const [event, line] of Object.entries(LINES)) {
    const file = join(out, `${event}-${slug}.wav`);
    if (existsSync(file) && flag !== "--again") continue;
    const parts = [...subject.map((text, i) => [text, line.name[i]]), ...line.sung];
    const take = join(work, event);
    execFileSync(process.execPath, [join(here, "whistlegraph-take.mjs"), take, `${said} ${line.tail}`, ...parts.map((p) => p[0])], { cwd: repo, stdio: ["ignore", "ignore", "inherit"] });
    const report = execFileSync(join(repo, "pop/.venv/bin/python"), ["-W", "ignore", join(here, "aesthetivox-chant.py"), `${take}.mp3`, `${take}.json`,
      parts.map((p) => p[1]).join(","), `${take}.wav`], { cwd: repo, encoding: "utf8" });
    renameSync(`${take}.wav`, file);
    console.log(`${event}-${slug}: ${report.trim().split("\n").pop()}`);
  }
} finally { rmSync(work, { recursive: true, force: true }); }
