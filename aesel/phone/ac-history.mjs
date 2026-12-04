// The login desk reads the same public profile as the AC profile piece.
// Only these short display strings cross into the UI. A model receives text
// only when a person chooses an item, edits the draft and sends it.
const trim = (value, size) => typeof value === "string" ? value.replace(/\s+/g, " ").trim().slice(0, size) : "";

export async function readACHistory(handle, request = fetch) {
  const owner = "@" + handle.toLowerCase();
  const base = "https://aesthetic.computer/api/profile-card?handle=" + encodeURIComponent(handle);
  async function read(query) {
    const res = await request(base + query, {cache: "no-store", credentials: "omit", signal: AbortSignal.timeout(12000)});
    if (!res.ok) throw Error("AC profile unavailable");
    const data = await res.json();
    if (typeof data?.handle !== "string" || data.handle.toLowerCase() !== owner) throw Error("AC profile changed");
    return data;
  }
  const [card, feed] = await Promise.allSettled([read(""), read("&kind=mime&page=0")]);
  const items = [];
  function add(kind, value, date) {
    const text = trim(value, 180), at = new Date(date || "").getTime();
    if (text && Number.isFinite(at)) items.push({kind, text, when: new Date(at).toISOString()});
  }
  if (card.status === "fulfilled") add("Mood", card.value.mood?.text, card.value.mood?.when);
  if (feed.status === "fulfilled" && Array.isArray(feed.value.posts)) {
    const names = {painting: "Painting", tape: "Tape", piece: "Piece", kidlisp: "KidLisp", whistlegraph: "Whistlegraph"};
    for (const post of feed.value.posts) {
      if (typeof post?.name !== "string" || post.name.toLowerCase() !== owner) continue;
      const media = post.media;
      if (!media) { add("Post", post.text || post.file?.name, post.when); continue; }
      if (typeof media.author !== "string" || media.author.toLowerCase() !== owner || !Object.hasOwn(names, media.kind)) continue;
      let ref = media.title || media.code || post.file?.name;
      if (media.kind === "piece" && typeof media.url === "string") {
        const prefix = "https://aesthetic.computer/" + post.name + "/";
        if (media.url.startsWith(prefix)) ref = media.url.slice("https://aesthetic.computer/".length);
      }
      add(names[media.kind], ref, post.when);
    }
  }
  items.sort((a, b) => b.when.localeCompare(a.when));
  const unavailable = card.status === "rejected" || feed.status === "rejected";
  return {items: items.slice(0, 5), notice: unavailable ? "Some AC history is unavailable." : items.length ? "" : "No public AC history yet."};
}
