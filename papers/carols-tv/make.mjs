#!/usr/bin/env node
// make.mjs — songs/*.song → carols-tv.tex, one song to a 16:9 screen.
//
// A .song file is a short head, a line of three dashes, then the melody:
//
//   title: Silent Night
//   credit: Music by Franz Xaver Gruber, 1818
//   source: silent-night-traditional        (the noobnotes.net page)
//   scale: 40                               (note size in points)
//   widths: 8.6 5.6                         (one per column, inches)
//   map: 1.1 0.55                           (fret and string spacing, inches)
//   key: .B is one octave below B.          (a sentence for the key)
//   ---
//   G-A-G/Silent E/night, G-A-G/Holy E/night
//
// One melody line is one sung line. A token is notes/syllable. Notes joined
// by "-" are sung on that syllable; a syllable ending in "-" carries on into
// the next token. ^C is the upper octave, .B the lower, ~ a held note.
// A blank line opens a gap, "|||" starts the next column, "# WORDS" sets a
// small label, and "@map" puts the fretboard there (default: end of the
// last column).
import { readFileSync, writeFileSync } from "fs";
import { dirname, join } from "path";
import { fileURLToPath } from "url";

const here = dirname(fileURLToPath(import.meta.url));

// The page order of the book.
const ORDER = [
  "o-holy-night", "the-first-noel", "silent-night", "joy-to-the-world",
  "hark-the-herald-angels-sing", "o-come-all-ye-faithful",
  "angels-we-have-heard-on-high", "away-in-a-manger", "what-child-is-this",
  "god-rest-ye-merry-gentlemen", "we-wish-you-a-merry-christmas", "jingle-bells", "deck-the-halls",
];

// Where each written note sits in open position: [fret, string], strings
// counted 0 (low E) to 5 (high e). Guitar reads an octave above where it
// sounds, so the middle-octave C is the A string, third fret.
const FRETS = {
  ".E": [0, 0], ".F": [1, 0], ".F#": [2, 0], ".G": [3, 0], ".G#": [4, 0],
  ".A": [0, 1], ".A#": [1, 1], ".Bb": [1, 1], ".B": [2, 1],
  "C": [3, 1], "C#": [4, 1], "D": [0, 2], "D#": [1, 2], "Eb": [1, 2],
  "E": [2, 2], "F": [3, 2], "F#": [4, 2], "G": [0, 3], "G#": [1, 3],
  "Ab": [1, 3], "A": [2, 3], "A#": [3, 3], "Bb": [3, 3], "B": [0, 4],
  "^C": [1, 4], "^C#": [2, 4], "^D": [3, 4], "^D#": [4, 4], "^E": [0, 5],
  "^F": [1, 5], "^F#": [2, 5], "^G": [3, 5], "^G#": [4, 5], "^A": [5, 5],
};

const texNote = (n) => {
  const body = n.replace(/^[\^.]/, "").replace("#", "\\#");
  if (n.startsWith("^")) return `\\up{${body}}`;
  if (n.startsWith(".")) return `\\dn{${body}}`;
  return body;
};
const texLyric = (s) => s.replace(/~/g, "\\hold{}").replace(/([#&%$_])/g, "\\$1");

function parse(text, file) {
  const [head, ...rest] = text.split(/^---\s*$/m);
  const song = { used: new Set(), columns: [[]] };
  for (const line of head.split("\n")) {
    const m = line.match(/^(\w+):\s*(.*)$/);
    if (m) song[m[1]] = m[2].trim();
  }
  for (const raw of rest.join("---").replace(/^\n+|\s+$/g, "").split("\n")) {
    const line = raw.trim();
    const column = song.columns[song.columns.length - 1];
    if (line === "|||") song.columns.push([]);
    else if (line === "") column.push({ gap: true });
    else if (line === "@map") column.push({ map: true });
    else if (line.startsWith("# ")) column.push({ label: line.slice(2) });
    else {
      const cells = line.split(/\s+/).map((token) => {
        const cut = token.indexOf("/");
        if (cut < 0) throw new Error(`${file}: "${token}" has no /syllable`);
        const notes = token.slice(0, cut).split("-");
        for (const n of notes) {
          if (!FRETS[n]) throw new Error(`${file}: no open-position fret for ${n}`);
          song.used.add(n);
        }
        const syllable = token.slice(cut + 1).replace(/_/g, " ");
        const macro = syllable.endsWith("-") ? "\\y" : "\\w";
        return `${macro}{${notes.map(texNote).join("\\jn ")}}{${texLyric(syllable)}}`;
      });
      column.push({ tex: `\\songline{${cells.join("")}}` });
    }
  }
  return song;
}

function fretboard(song, width) {
  const [x, y] = (song.map || "0.8 0.46").split(/\s+/);
  const notes = [...song.used].sort((a, b) => FRETS[a][1] - FRETS[b][1] || FRETS[a][0] - FRETS[b][0]);
  const frets = Math.max(4, ...notes.map((n) => FRETS[n][0]));
  const dots = notes.map((n) => {
    const octave = n.startsWith("^") ? "hi" : n.startsWith(".") ? "lo" : "mid";
    const label = n.replace("^", "\\textasciicircum ").replace("#", "\\#");
    return `\\fn{${octave}}{${FRETS[n][0]}}{${FRETS[n][1]}}{${label}}`;
  });
  const key = song.key ? ` ${song.key}` : "";
  return [
    `\\songmap[${frets}]{${x}in}{${y}in}{${dots.join("")}}`,
    `\\vspace{0.16in}`,
    `\\begin{minipage}{${Math.min(5.2, width)}in}\\songkey{${key}}\\end{minipage}`,
  ].join("\n");
}

function page(song) {
  const n = Number(song.scale || 30);
  const gap = Number(song.gap || (n * 0.45).toFixed(1));
  const pt = (v) => `${Number(v.toFixed(1))}pt`;
  const widths = song.widths.split(/\s+/);
  const hasMap = song.columns.some((c) => c.some((item) => item.map));
  if (!hasMap) song.columns[song.columns.length - 1].push({ gap: true }, { map: true });
  const columns = song.columns.map((column, i) => {
    const body = column.map((item, j) => {
      if (item.gap) return j === 0 ? "" : "\\vspace{0.26in}";
      if (item.map) return fretboard(song, Number(widths[i]));
      if (item.label) return `\\kicker{songaccent}{${item.label}}\\par\\vspace{0.14in}`;
      return item.tex;
    }).filter(Boolean).join("\n");
    return `\\begin{minipage}[t]{${widths[i]}in}\\vspace{0pt}\n${body}\n\\end{minipage}`;
  });
  return [
    `% ── ${song.title} · https://noobnotes.net/${song.source}/`,
    `\\songhead{${song.title}}`,
    `  {${song.credit}}`,
    `  {Letter notes from noobnotes.net\\sep Set by \\songhandle{@jeffrey} at \\ac{}}`,
    `\\vspace{0.24in}`,
    `\\songscale{${pt(n)}}{${pt(n * 0.565)}}{${pt(n * 0.735)}}{${pt(n * 0.72)}}{${pt(n * 0.24)}}{${pt(gap)}}`,
    `\\noindent${columns.join("%\n\\hfill\n")}\\par`,
    `\\vfill`,
  ].join("\n");
}

const pages = ORDER.map((slug) => page(parse(readFileSync(join(here, "songs", `${slug}.song`), "utf8"), slug)));

writeFileSync(join(here, "carols-tv.tex"), `% !TEX program = xelatex
% Carols for the television — ${pages.length} melodies in letter notes, one song to a
% 16:9 screen, for reading from across the room with a guitar in hand.
% GENERATED by make.mjs from songs/*.song. Edit those, then run
%   node papers/carols-tv/make.mjs
% Letter notes from noobnotes.net (fetched 2026-12-24), kept as those pages
% give them. The guitar map is an addition: open position, written pitch.
\\documentclass[10pt]{article}
\\usepackage[paperwidth=16in,paperheight=9in,top=0.42in,bottom=0.4in,left=0.7in,right=0.7in]{geometry}
\\usepackage[holiday]{../ac-song-sheet}
\\usepackage{hyperref}
\\hypersetup{hidelinks,pdftitle={Carols for the television, letter notes for guitar},pdfauthor={@jeffrey}}
\\begin{document}
${pages.join("\n\\newpage\n")}
\\end{document}
`);
console.log(`carols-tv.tex: ${pages.length} songs`);
