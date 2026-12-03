import { GM_PROGRAM_NAMES } from "/aesthetic.computer/lib/notepat-programs.mjs";
import { highlight } from "/microlangs-ink.mjs";

const byId = id => document.getElementById(id);
const languages = [...byId("catalog").querySelectorAll("details")];
const searchText = languages.map(row => row.textContent.toLowerCase());
byId("find").oninput = () => {
  const query = byId("find").value.trim().toLowerCase();
  languages.forEach((row, i) => { row.hidden = !searchText[i].includes(query); });
  byId("empty").hidden = languages.some(row => !row.hidden);
};
byId("find").parentElement.hidden = false;
byId("audition").hidden = false;
document.querySelectorAll("[data-ink]").forEach(highlight);

const picker = byId("program");
GM_PROGRAM_NAMES.forEach((name, i) => picker.add(new Option((i + 1) + " · " + name, i + 1)));
picker.value = 13;
const phrase = () => "{" + (picker.value === "1" ? "gm1" : picker.value) + "}cegh";
let context, run = 0, voices = [];
function stop() {
  run++;
  for (const voice of voices) voice.release(0.02);
  voices = [];
  byId("play").textContent = "Play";
  byId("status").textContent = "";
}
picker.onchange = () => {
  stop();
  byId("phrase").textContent = "clock " + phrase();
  highlight(byId("phrase"));
  byId("open-clock").href = "/clock~" + encodeURIComponent(phrase());
};
byId("play").onclick = async () => {
  if (byId("play").textContent === "Stop") return stop();
  const current = ++run;
  byId("play").textContent = "Stop";
  try {
    context ??= new AudioContext();
    await context.resume();
    if (run !== current) return;
    byId("status").textContent = "Loading instrument…";
    const { loadPatch } = await import("/aesthetic.computer/lib/gm.mjs");
    const patch = await loadPatch(Number(picker.value) - 1, context);
    const notes = [60, 64, 67, 72];
    const buffers = await Promise.all(notes.map(note => patch.prefetch(note)));
    if (run !== current) return;
    if (buffers.some(buffer => !buffer)) throw new Error();
    byId("status").textContent = "";
    const start = context.currentTime + 0.03;
    voices = notes.map((note, i) => patch.play(note, { when: start + i * 0.28, duration: 0.23, volume: 0.32 }));
    setTimeout(() => { if (current === run) stop(); }, 1400);
  } catch {
    if (run === current) { stop(); byId("status").textContent = "Couldn’t load this instrument. Try again."; }
  }
};
window.addEventListener("pagehide", stop);
