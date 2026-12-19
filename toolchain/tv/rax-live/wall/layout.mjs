export const services = ["YouTube", "Twitch", "TikTok"];
export const videoId = value => typeof value === "string" && /^[\w-]{11}$/.test(value);

export function videoIn(url) {
  try {
    const u = new URL(url);
    if (u.origin !== "https://www.youtube.com" || u.pathname !== "/watch") return;
    const id = u.searchParams.get("v");
    return videoId(id) ? id : undefined;
  } catch {}
}

export function serviceAt(url) {
  if (videoIn(url)) return "YouTube";
  try {
    const u = new URL(url);
    const path = u.pathname.replace(/\/$/, "");
    if (u.origin === "https://www.twitch.tv" && path === "/whistlegraph") return "Twitch";
    if (u.origin === "https://www.tiktok.com" && path === "/@whistlegraph/live") return "TikTok";
  } catch {}
}

export function destinations(id) {
  if (id !== undefined && !videoId(id)) throw Error("Invalid video");
  return [
    id ? "https://www.youtube.com/watch?v=" + id : "https://www.youtube.com/@whistlegraph/live",
    "https://www.twitch.tv/whistlegraph",
    "https://www.tiktok.com/@whistlegraph/live"
  ].map(url => url + "#rax-wall");
}

// Work areas use device-independent pixels. Support stacked monitors with
// negative offsets and a dock on any edge. Prefer the primary on a tie.
export function placements(displays) {
  const valid = displays.filter(d => d.isEnabled !== false &&
    d.workArea?.width > 0 && d.workArea.height > 0);
  valid.sort((a,b) => a.workArea.top - b.workArea.top ||
    Number(!!b.isPrimary) - Number(!!a.isPrimary) || a.workArea.left - b.workArea.left);
  const area = valid[0]?.workArea;
  if (!area) return services.map(() => ({}));
  const gap = area.width >= 1200 ? 6 : 2;
  const width = Math.floor((area.width - 4 * gap) / 3);
  const inset = Math.floor((area.width - 3 * width - 2 * gap) / 2);
  return services.map((_, i) => ({
    left:area.left + inset + (width + gap) * i, top:area.top + gap,
    width, height:area.height - gap * 2
  }));
}
