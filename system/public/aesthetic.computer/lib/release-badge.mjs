// Pixel positions for the same little release badge on the prompt and in Rax.
export const deploySteps = ["preparing", "copying", "installing", "restarting", "verifying"];

function ageOf(date, now) {
  const minutes = Math.floor((now - Date.parse(date)) / 60000);
  if (!Number.isFinite(minutes)) return "";
  if (minutes < 1) return "just now";
  if (minutes < 60) return minutes + "m ago";
  if (minutes < 1440) return Math.floor(minutes / 60) + "h ago";
  return Math.floor(minutes / 1440) + "d ago";
}

const colors = {
  age: [0x83dae0, 0x21606c],
  author: [0xffa6da, 0x843764],
  subject: [0xffeac2, 0x493b30],
};

export function createReleaseBadge() {
  const pause = 1800, msPerPixel = 75;
  let previousHash, scrolling = false, glyphs = [], length = 0, started = 0;
  return function paint(hash, commit, width, time, advance, draw, dark = true) {
    if (commit?.hash !== hash) commit = null;
    const changed = hash !== previousHash || Boolean(commit) !== scrolling;
    const lap = pause + length * msPerPixel;
    if (changed || (scrolling && time - started >= lap)) {
      // Refresh the age and message at the hash. Changing their widths while
      // scrolling moves all the following letters under the reader's eye.
      started = changed ? time : time - ((time - started) % lap);
      previousHash = hash;
      scrolling = Boolean(commit);
      glyphs = [];
      length = 0;
      const add = (run, role) => {
        for (const ch of run) {
          const w = advance(ch);
          glyphs.push({ ch, x: length, w, role });
          length += w;
        }
      };
      add(hash, "hash");
      if (commit) {
        const age = ageOf(commit.date, Date.now());
        const name = (commit.author || "").replace(/^https?:\/\//, "").replace(/^prompt\.ac\/(?=@)/, "");
        if (age) add("  " + age, "age");
        if (name) add(" " + (name === "Jeffrey Alan Scudder" ? "@jeffrey" : name), "author");
        if (commit.message) add(" " + commit.message.trim().slice(0, 180), "subject");
        length += 10;
      }
    }
    // Pause on the hash each lap. The next copy enters before the last leaves.
    const t = (time - started) % (pause + length * msPerPixel);
    const offset = commit ? Math.max(0, Math.floor((t - pause) / msPerPixel)) : 0;
    for (const start of offset ? [-offset, length - offset] : [0]) {
      for (const { ch, x, w, role } of glyphs) {
        const left = start + x;
        if (left >= width) break;
        if (left + w > 0 && ch !== " ") draw(ch, left, colors[role]?.[dark ? 0 : 1], x);
      }
    }
  };
}
